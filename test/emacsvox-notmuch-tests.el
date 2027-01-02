;;; emacsvox-notmuch-tests.el --- Notmuch advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'cl-lib)
(require 'ert)
(require 'ert-x)
(require 'package)
(package-initialize)
(require 'notmuch)

(defconst emacsvox-notmuch-test--module-load-kind
  (let ((requested (getenv "EMACSVOX_NOTMUCH_TEST_LOAD")))
    (cond
     ((or (null requested) (string= requested "")
          (string= requested "source"))
      'source)
     ((string= requested "compiled") 'compiled)
     (t
      (error
       "EMACSVOX_NOTMUCH_TEST_LOAD must be source or compiled, not %S"
       requested))))
  "Whether this test file explicitly loaded source or compiled Notmuch code.")

(defun emacsvox-notmuch-test--notification-events (content arguments)
  "Return compatibility cue and speech events for CONTENT and ARGUMENTS."
  (append
   (mapcar
    (lambda (action)
      (list 'icon (emacsvox-aural-compatibility-action-value action)))
    (plist-get arguments :compatibility-actions))
   (when content (list (list 'notify content)))))

(defun emacsvox-notmuch-test--compiled-file-version (file)
  "Return the Emacs version recorded in compiled FILE, or nil."
  (with-temp-buffer
    (insert-file-contents-literally file nil 0 256)
    (goto-char (point-min))
    (when (re-search-forward
           "^;;; in Emacs version \\([^\n]+\\)$" nil t)
      (match-string-no-properties 1))))

(defconst emacsvox-notmuch-test--repository-directory
  (file-name-as-directory
   (file-truename
    (expand-file-name
     "../" (file-name-directory (or load-file-name buffer-file-name)))))
  "Repository root containing the maintained Notmuch task guide.")

(defconst emacsvox-notmuch-test--loaded-module-path
  (let* ((source
          (expand-file-name
           "lisp/integrations/notmuch/emacsvox-notmuch.el"
           emacsvox-notmuch-test--repository-directory))
         (module
          (if (eq emacsvox-notmuch-test--module-load-kind 'compiled)
              (concat source "c")
            source)))
    (unless (file-readable-p module)
      (error "Requested Notmuch test module is unavailable: %s" module))
    (when (eq emacsvox-notmuch-test--module-load-kind 'compiled)
      (when (file-newer-than-file-p source module)
        (error "Compiled Notmuch test module is stale: %s" module))
      (let ((compiled-version
             (emacsvox-notmuch-test--compiled-file-version module)))
        (unless (equal compiled-version emacs-version)
          (error
           "Compiled Notmuch test module uses Emacs %s, running %s: %s"
           (or compiled-version "unknown") emacs-version module))))
    (dolist (dependency '("core/tables/emacsvox-table-reader.el" "integrations/emacsvox-shr.el"))
      (load (expand-file-name
             (concat "lisp/" dependency
                     (if (eq emacsvox-notmuch-test--module-load-kind 'compiled) "c" ""))
             emacsvox-notmuch-test--repository-directory)
            nil t t))
    ;; Select every extracted definition module explicitly.  A source test
    ;; must not silently reuse newer byte-code after an incremental build.
    (dolist (definition-source
             (directory-files
              (file-name-directory source) t "\\`emacsvox-notmuch-.+\\.el\\'"))
      (let ((definition-file
             (if (eq emacsvox-notmuch-test--module-load-kind 'compiled)
                 (concat definition-source "c")
               definition-source)))
        (when (eq emacsvox-notmuch-test--module-load-kind 'compiled)
          (unless (and (file-readable-p definition-file)
                       (not (file-newer-than-file-p definition-source definition-file))
                       (equal emacs-version
                              (emacsvox-notmuch-test--compiled-file-version definition-file)))
            (error "Missing, stale or incompatible Notmuch byte-code: %s"
                   definition-file)))
        (load definition-file nil t t)))
    (load module nil nil)
    (let ((loaded
           (symbol-file 'emacsvox-notmuch--bounded-source-range 'defun)))
      (unless loaded
        (error "Cannot identify the loaded Notmuch test module"))
      (setq loaded (file-truename loaded))
      (unless (equal loaded (file-truename module))
        (error
         "Loaded unexpected Notmuch test module: expected %s, got %s"
         module loaded))
      loaded))
  "Canonical path of the Notmuch module exercised by this test file.")

(defun emacsvox-notmuch-test--repository-file-string (file)
  "Return repository-relative FILE as a string."
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name file emacsvox-notmuch-test--repository-directory))
    (buffer-string)))

(defun emacsvox-test--notmuch-submission-recorder (record)
  "Return a native submission stub that passes logical events to RECORD."
  (lambda (content &rest arguments)
    (dolist (action (plist-get arguments :compatibility-actions))
      (funcall
       record
       (list
        'icon
        (emacsvox-aural-compatibility-action-value action))))
    (funcall record (list 'speak (substring-no-properties content)))
    'submission))

(cl-defmacro emacsvox-notmuch-test--with-fake-search-process
    ((process buffer properties status exit-status) &rest body)
  "Run BODY with PROCESS backed by mutable PROPERTIES for BUFFER.
STATUS and EXIT-STATUS supply its terminal state."
  (declare (indent 1) (debug t))
  `(cl-letf
       (((symbol-function 'get-buffer-process)
         (lambda (&optional target)
           (when (or (null target) (eq target ,buffer)) ,process)))
        ((symbol-function 'process-get)
         (lambda (_process property)
           (alist-get property ,properties)))
        ((symbol-function 'process-put)
         (lambda (_process property value)
           (setf (alist-get property ,properties) value)))
        ((symbol-function 'process-buffer)
         (lambda (_process) ,buffer))
        ((symbol-function 'process-status)
         (lambda (_process) ,status))
        ((symbol-function 'process-exit-status)
         (lambda (_process) ,exit-status)))
     ,@body))

(defun emacsvox-notmuch-test--insert-search-result (label result)
  "Insert a search row named LABEL carrying structured RESULT.
Return the beginning of the inserted row."
  (let ((start (point)))
    (insert label "\n")
    (put-text-property start (point) 'notmuch-search-result result)
    start))

(defun emacsvox-notmuch-test--insert-rendered-search-result (result)
  "Render synthetic Notmuch search RESULT and return its beginning."
  (let ((start (point-max)))
    (notmuch-search-show-result result start)
    start))

(defun emacsvox-notmuch-test--insert-show-message (label message)
  "Insert a synthetic Show MESSAGE row named LABEL and return its start."
  (let ((start (point)))
    (insert label "\n")
    (put-text-property
     start (1+ start) :notmuch-message-properties message)
    start))

(defun emacsvox-notmuch-test--insert-rendered-show-message (id visible)
  "Insert renderer-compatible Show message ID with body visibility VISIBLE."
  (let ((start (point)))
    (insert (format "Message %s\nBody %s\n" id id))
    (let* ((end (point))
           (message-overlay (make-overlay start end))
           (properties
            (list
             :id id
             :headers (list :From (format "Sender %s" id))
             :message-overlay message-overlay
             :message-visible visible)))
      (overlay-put message-overlay 'invisible (not visible))
      (put-text-property
       start end :notmuch-message-extent (cons start end))
      (put-text-property
       start (1+ start) :notmuch-message-properties properties))
    start))

(defun emacsvox-notmuch-test--show-visibilities ()
  "Return message visibility values from the current synthetic Show thread."
  (let (values)
    (notmuch-show-mapc
     (lambda ()
       (push
        (plist-get
         (notmuch-show-get-message-properties) :message-visible)
        values)))
    (nreverse values)))

(defun emacsvox-notmuch-test--displayed-scroll-feedback (target advice)
  "Exercise TARGET through ADVICE after scrolling a displayed Show buffer."
  (save-window-excursion
    (with-temp-buffer
      (setq major-mode 'notmuch-show-mode)
      (dotimes (index 80)
        (insert (format "visible %02d\n" (1+ index))))
      (goto-char (point-min))
      (forward-line 30)
      (let ((scroll-start (point))
            (window (selected-window))
            (ems--interactive-fn-name target)
            (calls 0)
            captured
            result)
        (goto-char (point-min))
        (set-window-buffer window (current-buffer))
        (set-window-point window (point))
        (set-window-start window (point))
        (cl-letf
            (((symbol-function 'emacsvox-notmuch--current-show-message-id)
              (lambda () "same"))
             ((symbol-function 'emacsvox-notmuch--submit-content)
              (lambda (&rest arguments) (setq captured arguments))))
          (setq
           result
           (funcall
            advice
            (lambda ()
              (cl-incf calls)
              (goto-char scroll-start)
              (set-window-point window scroll-start)
              (set-window-start window scroll-start)
              'scrolled))))
        (let* ((visible-start (window-start window))
               (visible-end (window-end window 'update))
               (expected
                (buffer-substring-no-properties visible-start visible-end)))
          (list
           :result result
           :calls calls
           :captured captured
           :expected expected
           :visible-start visible-start
           :scroll-start scroll-start))))))

(cl-defmacro emacsvox-notmuch-test--with-synthetic-show-tags (&rest body)
  "Run BODY with Show tag accessors backed by message properties per line."
  (declare (indent 0) (debug t))
  `(cl-letf
       (((symbol-function 'notmuch-show-move-to-message-top)
         (lambda () (beginning-of-line)))
        ((symbol-function 'notmuch-show-get-message-properties)
         (lambda ()
           (get-text-property
            (line-beginning-position) :notmuch-message-properties)))
        ((symbol-function 'notmuch-show-get-tags)
         (lambda ()
           (plist-get
            (get-text-property
             (line-beginning-position) :notmuch-message-properties)
            :tags)))
        ((symbol-function 'notmuch-show-get-message-id)
         (lambda (&optional _)
           (plist-get
            (get-text-property
             (line-beginning-position) :notmuch-message-properties)
            :id)))
        ((symbol-function 'notmuch-show-set-tags)
         (lambda (tags)
           (let ((message
                  (get-text-property
                   (line-beginning-position)
                   :notmuch-message-properties)))
             (setf (plist-get message :tags) tags)
             'updated)))
        ((symbol-function 'notmuch-show-mapc)
         (lambda (function)
           (save-excursion
             (goto-char (point-min))
             (while (< (point) (point-max))
               (funcall function)
               (forward-line 1)))))
        ((symbol-function 'notmuch-show-get-messages-ids-search)
         (lambda () "id:synthetic")))
     ,@body))

(ert-deftest emacsvox-notmuch-advice-is-current-and-direct ()
  "Current Notmuch targets use native advice directly."
  (require 'outline)
  (dolist (entry emacsvox-notmuch--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-notmuch-quit-interrupts-before-close-feedback ()
  "Confirm a real exit, including a prefix that quits from the last row."
  (require 'emacsvox-test-speech)
  (require 'notmuch-tree)
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (rename-buffer "Fruit basket" t)
      (setq-local header-line-format
                  (concat "Fruit basket | " (propertize "Private" 'secret ?*) " Apples"))
      (let ((destination (current-buffer)) (emacsvox-speak-messages nil))
        (dolist (mode '(notmuch-search-mode notmuch-show-mode notmuch-tree-mode))
          ;; Temporary buffers suppress the query functions that can refuse a kill.
          (let ((source (generate-new-buffer " *Notmuch quit test*")))
            (unwind-protect
                (progn
                  (switch-to-buffer source)
                  (funcall mode)
                  (let ((kill-buffer-query-functions (list #'ignore)))
                    (pcase-let ((`(,wire ,plans ,_ ,_)
                                 (emacsvox-test--command-output (key-binding "q"))))
                      (should (eq mode major-mode))
                      (should (= 1 (length plans)))
                      (should (string-search "Buffer still open" wire))
                      (should-not (string-search "/close-object." wire))))
                  (let* ((prefix (eq mode 'notmuch-tree-mode))
                         (command (key-binding (if prefix "n" "q"))))
                    (pcase-let* ((`(,wire ,plans ,history ,log)
                                  (emacsvox-test--command-output command (and prefix '(4))))
                                 (plan (car plans))
                                 (facts (emacsvox-aural-concrete-plan-facts plan)))
                      (should (eq (current-buffer) destination))
                      (should (equal '(destination-buffer destination-header)
                                     (mapcar #'emacsvox-aural-concrete-plan-object-id plans)))
                      (should (eq (plist-get facts :mail-action-kind) 'close))
                      (should (memq 'mail-view-closed (plist-get facts :events)))
                      (should (string-prefix-p "s\n" wire))
                      (let ((icon (string-search "/close-object." wire))
                            (name (string-search "Fruit" wire)))
                        (should (< icon name))
                        (should-not (string-search "/close-object." wire (1+ icon)))
                        (should-not (string-search "Fruit" wire (1+ name))))
                      (should (string-search "Apples" wire))
                      (emacsvox-test--check-live-only (list wire plans history log) "Private"))))
              (when (buffer-live-p source) (kill-buffer source)))))))))

(ert-deftest emacsvox-notmuch-tree-quit-preview-reads-the-selection ()
  "Closing just the preview leaves the selected row in focus."
  (require 'emacsvox-test-speech)
  (require 'notmuch-tree)
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (notmuch-tree-mode)
      (let* ((tree (current-buffer))
             (notmuch-tree-target-msg "found")
             (preview (generate-new-buffer " *Notmuch preview*"))
             (window (split-window-below)))
        (unwind-protect
            (progn
              (let ((inhibit-read-only t))
                (notmuch-tree-insert-forest
                 '((((:id "a" :match t :date_relative "today"
                      :headers (:From "Alice" :Subject "Coffee")))))))
              (goto-char (point-min))
              (setq-local notmuch-tree-message-window window)
              (setq-local notmuch-tree-message-buffer preview)
              (set-window-buffer window preview)
              (pcase-let ((`(,wire ,plans ,history ,_)
                           (emacsvox-test--command-output (key-binding "q"))))
                (should (eq (current-buffer) tree))
                (should-not (window-live-p window))
                (should (= 1 (length plans)))
                (should (string-search "Coffee" history))
                (should (< (string-search "/close-object." wire) (string-search "Alice" wire)))
                (should (string-search "Coffee" wire))))
          (when (buffer-live-p preview) (kill-buffer preview)))))))

(ert-deftest emacsvox-notmuch-mode-hooks-set-semantic-module ()
  "Notmuch buffers identify their semantic module independently of text."
  (with-temp-buffer
    (emacsvox-notmuch-enable-aural-context)
    (should (eq emacsvox-aural-module 'notmuch))
    (should (local-variable-p 'emacsvox-aural-module))))

(ert-deftest emacsvox-notmuch-task-guide-covers-live-keys-and-defaults ()
  "The task guide should agree with current Notmuch maps and Customize."
  (let* ((guide
          (emacsvox-notmuch-test--repository-file-string
           "info/emacsvox-body.texi"))
         (searchable-guide
          (mapconcat #'identity (split-string (downcase guide)) " ")))
    (dolist
        (binding
         '((notmuch-hello-mode-map "TAB" widget-forward)
           (notmuch-hello-mode-map "<backtab>" widget-backward)
           (notmuch-hello-mode-map "RET" widget-button-press)
           (notmuch-hello-mode-map "j" notmuch-jump-search)
           (notmuch-hello-mode-map "g" notmuch-refresh-this-buffer)
           (notmuch-hello-mode-map "m" notmuch-mua-new-mail)
           (notmuch-search-mode-map "n" notmuch-search-next-thread)
           (notmuch-search-mode-map "<down>" notmuch-search-next-thread)
           (notmuch-search-mode-map "p" notmuch-search-previous-thread)
           (notmuch-search-mode-map "<up>" notmuch-search-previous-thread)
           (notmuch-search-mode-map "RET" notmuch-search-show-thread)
           (notmuch-search-mode-map "SPC" notmuch-search-scroll-up)
           (notmuch-search-mode-map
            "C-c C-p" emacsvox-notmuch-speak-search-details)
           (notmuch-search-mode-map "+" notmuch-search-add-tag)
           (notmuch-search-mode-map "-" notmuch-search-remove-tag)
           (notmuch-search-mode-map "*" notmuch-search-tag-all)
           (notmuch-search-mode-map "a" notmuch-search-archive-thread)
           (notmuch-search-mode-map "g" notmuch-refresh-this-buffer)
           (notmuch-show-mode-map "n" notmuch-show-next-open-message)
           (notmuch-show-mode-map "p" notmuch-show-previous-open-message)
           (notmuch-show-mode-map "N" notmuch-show-next-message)
           (notmuch-show-mode-map "P" notmuch-show-previous-message)
           (notmuch-show-mode-map "SPC" notmuch-show-advance-and-archive)
           (notmuch-show-mode-map "DEL" notmuch-show-rewind)
           (notmuch-show-mode-map "RET" notmuch-show-toggle-message)
           (notmuch-show-mode-map "M-RET" notmuch-show-open-or-close-all)
           (notmuch-show-mode-map "J" emacsvox-notmuch-toggle-quotation)
           (notmuch-show-mode-map "C-c C-q" emacsvox-notmuch-toggle-quotations)
           (notmuch-show-mode-map
            "C-c C-p" emacsvox-notmuch-speak-show-position)
           (notmuch-show-mode-map "TAB" notmuch-show-next-button)
           (notmuch-show-mode-map
            "<backtab>" notmuch-show-previous-button)
           (notmuch-show-mode-map "w" notmuch-show-save-attachments)
           (notmuch-show-mode-map ". s" notmuch-show-save-part)
           (notmuch-show-mode-map ". v" notmuch-show-view-part)
           (notmuch-show-mode-map
            ". o" notmuch-show-interactively-view-part)
           (notmuch-show-mode-map ". m" notmuch-show-choose-mime-of-part)
           (notmuch-show-mode-map "+" notmuch-show-add-tag)
           (notmuch-show-mode-map "-" notmuch-show-remove-tag)
           (notmuch-show-mode-map "*" notmuch-show-tag-all)
           (notmuch-show-mode-map
            "a" notmuch-show-archive-message-then-next-or-next-thread)
           (notmuch-show-mode-map
            "A" notmuch-show-archive-thread-then-next)))
      (pcase-let ((`(,map ,key ,command) binding))
        (should (eq (lookup-key (symbol-value map) (kbd key)) command))
        (should
         (string-match-p
          (regexp-quote (format "@item %s\n" key)) guide))
        (should
         (string-match-p
          (regexp-quote (format "@code{%s}" command)) guide))))
    (dolist
        (entry
         '((emacsvox-notmuch-search-result-fields
            (authors subject date count tags))
           (emacsvox-notmuch-search-completion-style adaptive)
           (emacsvox-notmuch-automatic-field-character-limit 256)
           (emacsvox-notmuch-automatic-field-byte-limit 1024)
           (emacsvox-notmuch-automatic-total-character-limit 1000)
           (emacsvox-notmuch-automatic-total-byte-limit 4096)
           (emacsvox-notmuch-mime-node-limit 4096)
           (emacsvox-notmuch-mime-depth-limit 64)
           (emacsvox-notmuch-search-field-separator ", ")
           (emacsvox-notmuch-search-status-icons
            (("unread" . mail-unread)
             ("replied" . mail-replied)
             ("forwarded" . mail-forwarded)
             ("flagged" . mark-object)))
           (emacsvox-notmuch-show-message-fields
            (from date to cc tags attachments))
           (emacsvox-notmuch-show-field-separator ", ")
           (emacsvox-notmuch-show-status-icons
            (("unread" . mail-unread)
             ("replied" . mail-replied)
             ("forwarded" . mail-forwarded)
             ("flagged" . mark-object)))))
      (let ((option (car entry))
            (expected (cadr entry)))
        (should (custom-variable-p option))
        (should (equal (default-value option) expected))
        (should
         (or
          (string-match-p
           (regexp-quote (format "@item %s\n" option)) guide)
          (string-match-p
           (regexp-quote (format "@itemx %s\n" option)) guide)))))
    (dolist
        (topic
         '("asynchronous search completion"
           "notification stream"
           "killing the owning search buffer"
           "emacsvox-aural-presentation-history-limit"
           "follow replies in tree view"
           "emacsvox-message"
           "renderer metadata"
           "process property"
           "make compiled-notmuch-test"))
      (should
       (string-match-p (regexp-quote topic) searchable-guide)))))

(ert-deftest emacsvox-notmuch-task-guide-links-form-documentation-triangle ()
  "The manual, README, and generated reference should cross-link the guide."
  (let ((guide
         (emacsvox-notmuch-test--repository-file-string
          "info/emacsvox-body.texi"))
        (master
         (emacsvox-notmuch-test--repository-file-string
          "docs/manual/emacsvox.org"))
        (menu
         (emacsvox-notmuch-test--repository-file-string
          "info/preamble.texi"))
        (applications
         (emacsvox-notmuch-test--repository-file-string
          "info/emacsvox-body.texi"))
        (generated
         (emacsvox-notmuch-test--repository-file-string
          "info/docs.texi"))
        (readme
         (emacsvox-notmuch-test--repository-file-string "README.org")))
    (should (string-match-p "@node Notmuch Mail" guide))
    (should
     (string-match-p
      "@ref{emacsvox-notmuch,emacsvox-notmuch,,emacsvox-reference,}" guide))
    (should
     (string-match-p
      (regexp-quote "#+include: \"chapters/notmuch.org\"") master))
    (should (string-match-p "\\* Notmuch Mail: Notmuch Mail\\." menu))
    (should (string-match-p "@ref{Notmuch Mail, , Notmuch Mail}" applications))
    (should
     (string-match-p
      "file:docs/manual/chapters/notmuch\\.org.*Notmuch Mail workflow chapter"
      readme))
    (should (string-match-p "@node emacsvox-notmuch" generated))
    (should
     (string-match-p "@ref{Notmuch Mail,,,emacsvox" generated))
    (dolist
        (command
         '(emacsvox-notmuch-speak-search-result
           emacsvox-notmuch-speak-search-details
           emacsvox-notmuch-speak-show-message
           emacsvox-notmuch-speak-show-position
           emacsvox-notmuch-toggle-quotation
           emacsvox-notmuch-toggle-quotations))
      (should
       (string-match-p
        (regexp-quote (format "@deffn {Command} %s" command))
        generated)))))

(ert-deftest emacsvox-notmuch-search-arrows-match-thread-navigation ()
  "Search-buffer arrows use the same semantic navigation as n and p."
  (with-temp-buffer
    (use-local-map notmuch-search-mode-map)
    (dolist (keys '(("<down>" . "n")
                    ("<up>" . "p")))
      (should
       (eq
        (key-binding (kbd (car keys)))
        (key-binding (kbd (cdr keys))))))))

(ert-deftest emacsvox-notmuch-registers-mail-preview-examples ()
  "Notmuch supplies validated simulations for optional mail presentation."
  (dolist
      (definition
       '((notmuch-unread-message workflow-mail-unread)
         (notmuch-message-with-attachment workflow-mail-attachments)
         (notmuch-forwarded-message workflow-mail-forwarded)
         (notmuch-replied-message workflow-mail-replied)))
    (let ((example
           (emacsvox-aural-feature-fragment-example
            'mail-message-status-cues (car definition))))
      (should example)
      (should
       (eq
        (emacsvox-aural-feature-fragment-example-rule example)
        (cadr definition)))
      (should
       (equal
        (emacsvox-aural-feature-fragment-example-source example)
        "emacsvox-aural-provider-notmuch")))))

(ert-deftest emacsvox-notmuch-hello-navigation-speaks-search-name-and-count ()
  "Tabbing through saved searches should speak their names and counts."
  (with-temp-buffer
    (setq major-mode 'notmuch-hello-mode)
    (widget-insert "      42 ")
    (let* ((widget
            (widget-create
             'push-button
             :notmuch-search-terms "tag:inbox"
             "inbox"))
           (destination (copy-marker (widget-get widget :from)))
           (ems--interactive-fn-name 'widget-forward)
           events
           original-marker
           (original-calls 0))
      (widget-setup)
      (goto-char (point-min))
      (cl-letf
          (((symbol-function 'emacsvox-aural-submit)
            (emacsvox-test--notmuch-submission-recorder
             (lambda (event) (push event events)))))
        (should
         (eq
          (emacsvox--advice-widget-forward-notmuch-around
           (lambda (&rest _)
             (setq original-marker ems--interactive-fn-name)
             (cl-incf original-calls)
             (goto-char destination)
             'moved))
          'moved)))
      (should (= original-calls 1))
      (should-not original-marker)
      (should
       (equal
        (nreverse events)
        '((icon item) (speak "inbox, 42 messages")))))))

(ert-deftest emacsvox-notmuch-hello-speaks-formatted-counts-and-empty-search ()
  "Read the search field and formatted counts with widget speech loaded."
  ;; A session can load general widget support after the mail reader.
  (unless (featurep 'emacsvox-widget)
    (load (expand-file-name
           (concat "lisp/integrations/emacsvox-widget.el"
                   (if (eq emacsvox-notmuch-test--module-load-kind 'compiled) "c" ""))
           emacsvox-notmuch-test--repository-directory)
          nil t t))
  (dolist (separator '(" " "," "." " " ""))
    (with-temp-buffer
      (notmuch-hello-mode)
      (let ((inhibit-read-only t)
            (notmuch-hello-thousands-separator separator)
            spoken)
        (notmuch-hello-insert-search)
        (notmuch-hello-insert-buttons
         '((:name "Review 123" :query "tag:x" :count 13456)
           (:name "Next" :query "tag:y" :count 1234567)))
        (widget-setup)
        (goto-char (point-min))
        (cl-letf (((symbol-function 'emacsvox-aural-submit)
                   (lambda (text &rest _) (push text spoken))))
          (dolist (key '("TAB" "TAB" "TAB" "<backtab>" "<backtab>"))
            (call-interactively (key-binding (kbd key)))))
        (should (equal (nreverse spoken)
                       '("Search field" "Review 123, 13456 messages" "Next, 1234567 messages"
                         "Review 123, 13456 messages" "Search field")))))))

(ert-deftest emacsvox-notmuch-hello-saved-search-uses-the-displayed-button ()
  "Follow the marks, voices and displayed words on the saved search itself."
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (dolist (kind '(text overlay whole muted folded replacement count))
      (ert-info ((format "Saved search with %s" kind))
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (notmuch-hello-mode)
          (setq-local voice-lock-mode t)
          (let ((inhibit-read-only t)
                (notmuch-hello-thousands-separator ","))
            (notmuch-hello-insert-search)
            (notmuch-hello-insert-buttons
             '((:name "Red Oranges Jam" :query "tag:PrivateQuery" :count 12345)
               (:name "Other" :query "tag:other" :count 1)))
            (widget-setup)
            (goto-char (point-min))
            (search-forward "Oranges")
            (let* ((beg (match-beginning 0))
                   (end (match-end 0))
                   (button (widget-at beg)))
              (pcase kind
                ('text (put-text-property beg end 'secret t))
                ('overlay (overlay-put (make-overlay beg end) 'secret t))
                ('whole (overlay-put (make-overlay (widget-get button :from)
                                                   (widget-get button :to))
                                     'secret t))
                ('muted (put-text-property beg end 'personality 'inaudible))
                ('folded (overlay-put (make-overlay beg end) 'invisible t))
                ('replacement (overlay-put (make-overlay beg end) 'display "Apples"))
                ('count (search-backward "12,345")
                        (overlay-put (make-overlay (match-beginning 0) (match-end 0))
                                     'secret t)))
              (goto-char (point-min))
              (emacsvox-test--command-output (key-binding (kbd "TAB")))
              (dolist (key '("TAB" "<backtab>"))
                (let* ((out (emacsvox-test--command-output (key-binding (kbd key))))
                       (wire (car out)))
                  (should (eq button (widget-at)))
                  (should (equal "tag:PrivateQuery" (widget-get button :notmuch-search-terms)))
                  (should-not (string-search "PrivateQuery" (prin1-to-string out)))
                  (should (= (length (cadr out)) 1))
                  (should (string-search "/item." wire))
                  (should-not (string-search "/button." wire))
                  (dolist (word '("Red" "Jam" "12345 messages"))
                    (should (string-search word wire)))
                  (pcase kind
                    ((or 'text 'overlay 'whole)
                     (emacsvox-test--check-live-only out "Oranges"))
                    ('count (emacsvox-test--check-live-only out "12345"))
                    (_ (should-not (string-search "Oranges" wire))))
                  (when (eq kind 'replacement)
                    (should (string-search "Apples" wire))))
                (emacsvox-test--command-output (key-binding (kbd "TAB")))))))))))

(ert-deftest emacsvox-notmuch-hello-widget-label-is-bounded ()
  "Automatic Hello navigation does not submit an arbitrary widget label."
  (with-temp-buffer
    (setq major-mode 'notmuch-hello-mode)
    (let* ((label (make-string 200000 ?w))
           (widget (widget-create 'push-button label))
           spoken)
      (widget-setup)
      (goto-char (widget-get widget :from))
      (cl-letf
          (((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest _arguments)
              (setq spoken (substring-no-properties content)))))
        (emacsvox-notmuch--hello-widget-summary))
      (should
       (<=
        (length spoken)
        emacsvox-notmuch-automatic-field-character-limit))
      (should
       (equal
        spoken
        (concat
         "… [widget label shortened: 200000 characters omitted; "
         "RET opens full details] button"))))))

(ert-deftest emacsvox-notmuch-sender-line-after-hidden-quote-is-spoken ()
  "A cursor in the preceding folded quote speaks the visible sender row."
  (with-temp-buffer
    (setq major-mode 'notmuch-show-mode)
    (insert "Previous message\n")
    (let ((hidden-start (point)))
      (insert "Hidden quoted message\nHidden quoted details\n")
      (let* ((sender-start (point))
             (fold (make-overlay hidden-start sender-start))
             (sender "Sender <sender@example.com> (today) (unread)")
             spoken)
        (insert sender "\nSubject: A reply\n")
        (overlay-put fold 'invisible t)
        (goto-char hidden-start)
        (let ((before (buffer-string)))
          (cl-letf (((symbol-function 'emacsvox-aural-submit)
                     (lambda (text &rest _)
                       (push (substring-no-properties text) spoken))))
            (emacsvox-speak-line))
          (should (equal spoken (list sender)))
          (should (= (point) hidden-start))
          (should (equal-including-properties before (buffer-string)))
          (should (overlay-get fold 'invisible)))))))

(ert-deftest emacsvox-notmuch-show-visual-lines-leave-blank-policy-to-core ()
  "Notmuch should not duplicate core visual-line blank presentation."
  (dolist (case '((notmuch-show-mode "")
                  (notmuch-show-mode "  ")
                  (notmuch-show-mode "content")
                  (fundamental-mode "")))
    (with-temp-buffer
      (insert (nth 1 case))
      (goto-char (point-min))
      (setq major-mode (nth 0 case))
      (let (events)
        (cl-letf (((symbol-function 'tts-stop)
                   (lambda (&rest _)
                     (ert-fail "Notmuch stopped core visual speech")))
                  ((symbol-function 'emacsvox-speak--present-line-condition)
                   (lambda (&rest _)
                     (ert-fail "Notmuch duplicated core blank feedback"))))
          (emacsvox--advice-emacsvox-speak-visual-line-notmuch-around
           (lambda (&rest _)
             (push '(original) events))))
        (should (equal (nreverse events) '((original))))))))

(defconst emacsvox-notmuch-test--search-result
  '(:authors "Alice Smith|Bob Jones"
    :subject "Project update"
    :date_relative "yesterday"
    :matched 2
    :total 5
    :tags ("inbox" "unread" "flagged" "work")
    :orig-tags ("inbox" "unread" "flagged" "work"))
  "Representative Notmuch search result used by speech tests.")

(defconst emacsvox-notmuch-test--show-message
  '(:date_relative "today"
    :tags ("inbox" "unread" "flagged")
    :orig-tags ("inbox" "unread" "flagged")
    :headers
    (:From "Alice Smith <alice@example.com>"
     :Subject "Project update"
     :Date "Sat, 25 Jul 2026 10:30:00 +1000"
     :To "Bart Bunting <bart@example.com>"
     :Cc "Project Team <team@example.com>")
    :body
    ((:content-type "multipart/mixed"
      :content
      ((:content-type "text/plain" :content "Hello")
       (:content-type "application/pdf" :filename "report.pdf")
       (:content-type "message/rfc822"
        :content
        ((:headers (:From "Carol <carol@example.com>")
          :body
          ((:content-type "image/png" :filename "chart.png")))))))))
  "Representative Notmuch show message used by speech tests.")

(defun emacsvox-notmuch-test--nested-mime-body (depth &optional attachment)
  "Return a synthetic MIME body with ATTACHMENT below DEPTH containers."
  (let ((node
         (or attachment '(:content-type "text/plain" :content "body"))))
    (dotimes (_ depth)
      (setq node
            (list :content-type "multipart/mixed" :content node)))
    (list node)))

(ert-deftest emacsvox-notmuch-mime-scan-is-complete-for-normal-message ()
  "The iterative scan preserves exact attachment results for ordinary mail."
  (let ((scan
         (emacsvox-notmuch--attachment-scan
          (plist-get emacsvox-notmuch-test--show-message :body))))
    (should (= (plist-get scan :count) 2))
    (should (plist-get scan :complete))
    (should (<= (plist-get scan :nodes) emacsvox-notmuch-mime-node-limit))))

(ert-deftest emacsvox-notmuch-mime-scan-bounds-deep-input ()
  "A deeply nested MIME body returns unknown instead of recursing in Lisp."
  (let* ((emacsvox-notmuch-mime-depth-limit 16)
         (body
          (emacsvox-notmuch-test--nested-mime-body
           250
           '(:content-type "application/pdf" :filename "deep.pdf")))
         (scan (emacsvox-notmuch--attachment-scan body)))
    (should-not (plist-get scan :complete))
    (should (= (plist-get scan :count) 0))
    (should
     (equal
      (emacsvox-notmuch--attachment-summary scan)
      "attachment scan incomplete"))))

(ert-deftest emacsvox-notmuch-mime-scan-reports-conservative-lower-bound ()
  "A found attachment remains truthful when another MIME branch is too deep."
  (let* ((emacsvox-notmuch-mime-depth-limit 8)
         (body
          (list
           '(:content-type "application/pdf" :filename "visible.pdf")
           (car
            (emacsvox-notmuch-test--nested-mime-body
             100
             '(:content-type "image/png" :filename "deep.png")))))
         (scan (emacsvox-notmuch--attachment-scan body))
         (facts (emacsvox-notmuch-message-facts (list :body body))))
    (should-not (plist-get scan :complete))
    (should (= (plist-get scan :count) 1))
    (should
     (equal
      (emacsvox-notmuch--attachment-summary scan)
      "at least 1 attachment"))
    (should (memq 'has-attachments (plist-get facts :states)))))

(ert-deftest emacsvox-notmuch-mime-scan-bounds-broad-input ()
  "A broad MIME list cannot exceed the configured node budget."
  (let* ((emacsvox-notmuch-mime-node-limit 40)
         (body
          (make-list
           5000
           '(:content-type "application/pdf" :filename "broad.pdf")))
         (scan (emacsvox-notmuch--attachment-scan body)))
    (should-not (plist-get scan :complete))
    (should (<= (plist-get scan :nodes) 40))
    (should (<= (plist-get scan :count) 5000))))

(ert-deftest emacsvox-notmuch-mime-scan-handles-cycles-and-improper-lists ()
  "Malformed MIME graphs terminate and expose an incomplete result."
  (let* ((cycle (list nil))
         (improper
          (cons
           '(:content-type "application/pdf" :filename "seen.pdf")
           'malformed-tail)))
    (setcar cycle cycle)
    (dolist (body (list cycle improper))
      (let ((scan (emacsvox-notmuch--attachment-scan body)))
        (should-not (plist-get scan :complete))
        (should
         (<=
          (plist-get scan :nodes)
          emacsvox-notmuch-mime-node-limit))))))

(ert-deftest emacsvox-notmuch-incomplete-scan-never-claims-no-attachment ()
  "Unknown attachment state stays unknown in fields and semantic facts."
  (let* ((emacsvox-notmuch-mime-depth-limit 1)
         (body (emacsvox-notmuch-test--nested-mime-body 20))
         (message (list :body body))
         (facts (emacsvox-notmuch-message-facts message))
         (field
          (substring-no-properties
           (emacsvox-notmuch--format-show-field 'attachments message))))
    (should (equal field "attachment scan incomplete"))
    (should-not (memq 'has-attachments (plist-get facts :states)))))

(ert-deftest emacsvox-notmuch-formats-semantic-search-result ()
  "Search results use semantic fields, native faces, and silent statuses."
  (let* ((summary
          (emacsvox-notmuch-format-search-result
           emacsvox-notmuch-test--search-result))
         (plain (substring-no-properties summary)))
    (should
     (equal
      plain
      "Alice Smith, Bob Jones, Project update, yesterday, 2 of 5, inbox work"))
    (should-not (string-match-p "unread\\|flagged" plain))
    (should
     (eq (get-text-property 0 'face summary)
         'notmuch-search-matching-authors))
    (should
     (eq
      (get-text-property (string-match "Bob Jones" summary) 'face summary)
      'notmuch-search-non-matching-authors))
    (should
     (eq
      (get-text-property (string-match "Project update" summary) 'face summary)
      'notmuch-search-subject))
    (should
     (eq
      (get-text-property (string-match "yesterday" summary) 'face summary)
      'notmuch-search-date))
    (should
     (eq
      (get-text-property (string-match "2 of 5" summary) 'face summary)
      'notmuch-search-count))))

(ert-deftest emacsvox-notmuch-fields-carry-semantic-facts ()
  "Formatted fields retain voices while exposing semantic kind and module."
  (let* ((summary
          (emacsvox-notmuch-format-search-result
           emacsvox-notmuch-test--search-result))
         (subject (string-match "Project update" summary)))
    (should
     (eq
      (get-text-property subject 'face summary)
      'notmuch-search-subject))
    (should
     (equal
      (get-text-property
       subject emacsvox-aural-facts-property summary)
      '(:role field :field-kind subject)))
    (should
     (eq
      (get-text-property
       subject emacsvox-aural-module-property summary)
      'notmuch))))

(ert-deftest emacsvox-notmuch-fields-validate-while-opening-message ()
  "Message fields remain semantic content during a state-change opening."
  (let* ((summary
          (emacsvox-notmuch-format-show-message
           emacsvox-notmuch-test--show-message))
         (facts
          (get-text-property
           0 emacsvox-aural-facts-property summary)))
    (should
     (emacsvox-aural-normalize-input
      facts
      '(:module notmuch :mode notmuch-show-mode
        :occasion state-change)))))

(ert-deftest emacsvox-notmuch-current-tags-in-search-and-show ()
  "A removed tag stays in the display history but leaves speech and status cues."
  (let ((emacsvox-notmuch-search-result-fields '(tags))
        (emacsvox-notmuch-show-message-fields '(tags))
        (notmuch-tag--format-cache (make-hash-table :test #'equal))
        (notmuch-tag-added-formats '((".*" (concat "new " tag))))
        (notmuch-tag-formats '(("quiet")))
        (item '(:tags ("inbox" "project" "quiet" "unread")
                :orig-tags ("inbox" "flagged" "removed" "quiet")))
        events)
    (let ((display (notmuch-tag-format-tags
                    (plist-get item :tags) (plist-get item :orig-tags))))
      (should (string-match-p "removed" display))
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (emacsvox-test--notmuch-submission-recorder
                  (lambda (event) (push event events)))))
        (dolist (reader '(emacsvox-notmuch-speak-search-result
                          emacsvox-notmuch-speak-show-message))
          (setq events nil)
          (funcall reader item)
          (should (equal (nreverse events)
                         '((icon mail-unread) (speak "inbox new project"))))))
      (should (equal-including-properties
               display
               (notmuch-tag-format-tags
                (plist-get item :tags) (plist-get item :orig-tags)))))))

(ert-deftest emacsvox-notmuch-removed-tags-use-no-summary-budget ()
  "Old tags cannot displace current information or add an omission notice."
  (let ((emacsvox-notmuch--automatic-presentation-p t)
        (emacsvox-notmuch-search-result-fields '(tags))
        (emacsvox-notmuch-automatic-field-character-limit 200))
    (should (equal
             (emacsvox-notmuch-format-search-result
              (list :tags '("work") :orig-tags (list (make-string 20000 ?a))))
             "work"))))

(ert-deftest emacsvox-notmuch-status-feedback-shares-message-facts ()
  "Status cues and message speech enter one semantic submission."
  (let (captured)
    (cl-letf
        (((symbol-function 'emacsvox-aural-submit)
          (lambda (content &rest arguments)
            (setq captured (list content arguments)))))
      (emacsvox-notmuch-speak-search-result
       emacsvox-notmuch-test--search-result))
    (let ((arguments (cadr captured)))
      (should (stringp (car captured)))
      (should (eq (plist-get arguments :module) 'notmuch))
      (should (eq (plist-get arguments :occasion) 'navigation))
      (should
       (eq (plist-get (plist-get arguments :facts) :role) 'message))
      (should
       (equal
        (plist-get (plist-get arguments :facts) :states)
        '(unread flagged)))
      (should
       (equal
        (mapcar
         #'emacsvox-aural-compatibility-action-value
         (plist-get arguments :compatibility-actions))
        '(mail-unread mark-object))))))

(ert-deftest emacsvox-notmuch-recognizes-replied-and-forwarded-statuses ()
  "Replied and forwarded tags produce portable facts and distinct cues."
  (let* ((message '(:tags ("forwarded" "replied")))
         (facts (emacsvox-notmuch-message-facts message))
         (actions
          (emacsvox-notmuch--status-compatibility-actions
           message emacsvox-notmuch-search-status-icons 'navigation)))
    (should
     (equal
      (plist-get facts :states)
      '(replied forwarded)))
    (should
     (equal
      (mapcar
       #'emacsvox-aural-compatibility-action-value
       actions)
      '(mail-replied mail-forwarded)))))

(ert-deftest emacsvox-notmuch-attachment-cue-overlaps-message-content ()
  "The compatibility path places one attachment cue alongside the message."
  (let* ((emacsvox-aural-enabled-feature-fragments nil)
         (actions
          (emacsvox-notmuch--status-compatibility-actions
           emacsvox-notmuch-test--show-message
           nil 'navigation t)))
    (should (= (length actions) 1))
    (should
     (eq
      (emacsvox-aural-compatibility-action-value (car actions))
      'mail-has-attachment))
    (should
     (eq
      (emacsvox-aural-compatibility-action-phase (car actions))
      'before))))

(ert-deftest emacsvox-notmuch-inspection-retains-compatibility-status-cues ()
  "Navigation-only semantic rules do not silence inspection feedback."
  (let* ((emacsvox-aural-enabled-feature-fragments
          '(mail-message-status-cues))
         (actions
          (emacsvox-notmuch--status-compatibility-actions
           emacsvox-notmuch-test--show-message
           emacsvox-notmuch-show-status-icons 'inspection t)))
    (should
     (equal
      (mapcar
       (lambda (action)
         (list
          (emacsvox-aural-compatibility-action-value action)
          (emacsvox-aural-compatibility-action-phase action)))
       actions)
      '((mail-unread before)
        (mark-object before)
        (mail-has-attachment before))))))

(ert-deftest emacsvox-notmuch-boundary-feedback-uses-one-native-submission ()
  "A search boundary carries its cue and semantics in one submission."
  (let (captured)
    (cl-letf
        (((symbol-function 'emacsvox-aural-submit)
          (lambda (content &rest arguments)
            (setq captured (cons content arguments))
            'submission)))
      (should
       (eq
        (emacsvox-notmuch--search-boundary-feedback 'forward)
        'submission)))
    (pcase-let* ((`(,content . ,arguments) captured)
                 (actions
                  (plist-get arguments :compatibility-actions)))
      (should (equal content "End of search results"))
      (should
       (equal
        (plist-get arguments :facts)
        '(:role mail-view :mail-view-kind search
          :mail-action-kind select :events (operation-failed))))
      (should (eq (plist-get arguments :module) 'notmuch))
      (should (eq (plist-get arguments :occasion) 'navigation))
      (should (= (length actions) 1))
      (should
       (eq
        (emacsvox-aural-compatibility-action-value (car actions))
        'warn-user)))))

(ert-deftest emacsvox-notmuch-empty-text-feedback-is-action-only ()
  "Empty feedback uses one native action transaction without empty speech."
  (let (captured)
    (cl-letf
        (((symbol-function 'emacsvox-aural-submit)
          (lambda (&rest _)
            (ert-fail "Empty text entered content submission")))
         ((symbol-function 'emacsvox-aural-submit-actions)
          (lambda (&rest arguments) (setq captured arguments))))
      (emacsvox-notmuch--submit-text-feedback
       '(:role mail-view :mail-view-kind search)
       'navigation 'warn-user ""))
    (should
     (equal
      (plist-get captured :facts)
      '(:role mail-view :mail-view-kind search)))
    (should (eq (plist-get captured :module) 'notmuch))
    (should (eq (plist-get captured :occasion) 'navigation))
    (should
     (equal
      (mapcar
       #'emacsvox-aural-compatibility-action-value
       (plist-get captured :compatibility-actions))
      '(warn-user)))))

(ert-deftest emacsvox-notmuch-native-boundary-presents-one-transaction ()
  "A search boundary resolves once and obeys the auditory-icon setting."
  (dolist (icons-enabled '(t nil))
    (let ((emacsvox-aural-active-scheme 'default)
          (emacsvox-aural-enabled-feature-fragments nil)
          (emacsvox-aural-user-rules nil)
          (emacsvox-aural-session-rules nil)
          (emacsvox-aural-buffer-rules nil)
          (emacsvox-aural-presentation-history nil)
          (emacsvox-aural-presentation-history-limit 20)
          (emacsvox-aural--presentation-sequence 0)
          (emacsvox-aural--submission-sequence 0)
          (emacsvox-aural-plan-presented-hook nil)
          (emacsvox-use-icons icons-enabled)
          (emacsvox-aural-face-presentation-enabled t)
          (voice-lock-mode t)
          events
          submission)
      (cl-letf
          (((symbol-function 'tts-speak)
            (lambda (prepared)
              (with-temp-buffer
                (insert prepared)
                (tts-audio-format (point-min) (point-max)))))
           ((symbol-function 'emacsvox-queue-resource)
            (lambda (_resource) (push 'cue events)))
           ((symbol-function 'tts-voice-reset-code)
            (lambda () "RESET"))
           ((symbol-function 'tts--protocol-queue-code) #'ignore)
           ((symbol-function 'tts--protocol-queue-text)
            (lambda (text) (push (list 'text text) events)))
           ((symbol-function 'tts--protocol-silence) #'ignore))
        (setq
         submission
         (emacsvox-notmuch--search-boundary-feedback 'forward)))
      (should (emacsvox-aural-submission-p submission))
      (should
       (equal
        (nreverse events)
        (if icons-enabled
            '(cue (text "End of search results"))
          '((text "End of search results")))))
      (should (= (length emacsvox-aural-presentation-history) 1))
      (should
       (= (emacsvox-aural-presentation-record-transaction-id
           (emacsvox-aural-last-presentation))
          1))
      (let* ((plans (emacsvox-aural-submission-plans submission))
             (plan (car plans))
             (content (emacsvox-aural-concrete-plan-content plan))
             (context (emacsvox-aural-concrete-plan-context plan)))
        (should (= (length plans) 1))
        (should
         (equal
          (emacsvox-aural-concrete-plan-facts plan)
          '(:role mail-view :events (operation-failed)
            :mail-action-kind select :mail-view-kind search)))
        (should
         (equal
          (mapcar
           #'emacsvox-aural-concrete-action-cue
           (emacsvox-aural-concrete-plan-before plan))
          (and icons-enabled '(warn-user))))
        (should
         (eq (emacsvox-aural-concrete-content-voice-request content) 'default))
        (should (eq (plist-get context :module) 'notmuch))
        (should (eq (plist-get context :occasion) 'navigation))
        (should
         (eq (plist-get context :icons-enabled) icons-enabled))))))

(ert-deftest emacsvox-notmuch-status-fragment-resolves-once-per-message ()
  "One message transaction emits each status action once."
  (let* ((message (copy-tree emacsvox-notmuch-test--show-message))
         (emacsvox-notmuch-show-status-icons
          '(("unread" . mail-unread)
            ("replied" . mail-replied)
            ("forwarded" . mail-forwarded)
            ("flagged" . mark-object)))
         (emacsvox-aural-enabled-feature-fragments
          '(mail-message-status-cues))
         (emacsvox-aural-feature-fragment-order nil)
         (emacsvox-aural-user-rules nil)
         (emacsvox-aural-session-rules nil)
         (emacsvox-aural-buffer-rules nil)
         (emacsvox-aural-active-scheme 'default)
         (emacsvox-aural-configuration-generation 0)
         (emacsvox-aural--current-rules-cache
          (make-hash-table :test #'equal))
         (emacsvox-aural--provider-cache
          (make-hash-table :test #'equal))
         (emacsvox-sounds-current-pack 'chimes)
         (emacsvox-use-icons t)
         traces)
    (setf
     (plist-get message :tags)
     '("inbox" "unread" "replied" "forwarded" "flagged"))
    (cl-labels
        ((record-plan
          (kind text plan)
          (push
           (list
            kind
            text
            (mapcar
             #'emacsvox-aural-concrete-action-id
             (emacsvox-aural-concrete-plan-before plan))
            (mapcar
             #'emacsvox-aural-concrete-action-id
             (emacsvox-aural-concrete-plan-after plan)))
           traces)))
      (cl-letf
          (((symbol-function 'tts-speak)
            (lambda (text)
              (let ((position 0))
                (while (< position (length text))
                  (let* ((next
                          (next-single-property-change
                           position
                           emacsvox-aural-concrete-plan-property
                           text
                           (length text)))
                         (plan
                          (emacsvox-aural-concrete-plan-at
                           position text)))
                    (record-plan
                     'speech
                     (substring-no-properties text position next)
                     plan)
                    (setq position next)))))))
        (emacsvox-notmuch-speak-show-message message)))
    (setq traces (nreverse traces))
    (let* ((separators
            (cl-remove-if-not
             (lambda (trace)
               (and
                (eq (car trace) 'speech)
                (equal (cadr trace) ", ")))
             traces))
           (before (apply #'append (mapcar #'caddr traces)))
           (after (apply #'append (mapcar #'cadddr traces))))
      (should
       (equal
        (caddr (car traces))
        '(workflow-mail-unread-cue
          workflow-mail-replied-cue
          workflow-mail-forwarded-cue
          workflow-mail-flagged-cue
          workflow-mail-attachments-cue)))
      (should-not after)
      (should (= (length separators) 5))
      (dolist (separator separators)
        (should (equal (cddr separator) '(nil nil))))
      (should
       (= (cl-count 'compatibility-mail-unread-1-legacy-cue before) 0))
      (should
       (= (cl-count 'compatibility-mail-replied-1-legacy-cue before) 0))
      (should
       (= (cl-count 'compatibility-mail-forwarded-1-legacy-cue before) 0))
      (should (= (cl-count 'workflow-mail-unread-cue before) 1))
      (should (= (cl-count 'workflow-mail-replied-cue before) 1))
      (should (= (cl-count 'workflow-mail-forwarded-cue before) 1))
      (should (= (cl-count 'workflow-mail-flagged-cue before) 1))
      (should (= (cl-count 'workflow-mail-attachments-cue before) 1)))))

(ert-deftest emacsvox-notmuch-search-summary-respects-fields-in-the-displayed-row ()
  "Read visible marks live, respect a mute and leave the result data alone."
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (notmuch-search-mode)
    (let* ((result (copy-tree emacsvox-notmuch-test--search-result))
           (voice-lock-mode t)
           (inhibit-read-only t)
           (emacsvox-notmuch-search-result-fields '(subject authors date tags)))
      (setf (plist-get result :thread) "1"
            (plist-get result :subject) "Smith orchard Pears"
            (plist-get result :authors) "Alice Smith|Robert Brown"
            (plist-get result :tags) '("inbox" "garden" "unread"))
      (emacsvox-notmuch-test--insert-rendered-search-result result)
      (goto-char (point-min))
      (search-forward "Alice")
      (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
      (search-forward "Smith")
      (put-text-property (match-beginning 0) (point) 'personality 'inaudible)
      (search-forward "Brown")
      (put-text-property (match-beginning 0) (point)
                         'emacsvox-aural--password-source 'concealed-text)
      (search-forward "Pears")
      (put-text-property (match-beginning 0) (point) 'secret t)
      (search-forward "garden")
      (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
      (goto-char (point-min))
      (set-buffer-modified-p nil)
      (dolist (command '(emacsvox-notmuch-speak-search-result
                         emacsvox-notmuch-speak-search-details))
        (let ((out (emacsvox-test--command-output command)))
          (dolist (word '("Alice" "Pears" "garden"))
            (emacsvox-test--check-live-only out word))
          (should (string-search "Smith orchard" (nth 2 out)))
          (should (= 1 (1- (length (split-string (car out) "Smith")))))
          (should-not (string-search "Brown" (prin1-to-string out)))
          (should (string-search "Robert" (nth 2 out)))))
      (should-not (buffer-modified-p))
      (should-not (text-properties-at 0 (plist-get result :authors)))
      (should-not (text-properties-at 0 (plist-get result :subject)))
      (should-not (text-properties-at 0 (car (plist-get result :tags)))))))

(ert-deftest emacsvox-notmuch-search-marks-follow-the-displayed-occurrence ()
  "Respect repeated names and keep a mute outside the automatic prefix local."
  (with-temp-buffer
    (notmuch-search-mode)
    (let ((inhibit-read-only t)
          (result (copy-tree emacsvox-notmuch-test--search-result))
          (emacsvox-notmuch-search-result-fields '(authors subject)))
      (setf (plist-get result :authors) "Liz King|John King"
            (plist-get result :subject) (concat "Orchard " (make-string 320 ?x) " Last"))
      (emacsvox-notmuch-test--insert-rendered-search-result result)
      (goto-char (point-min))
      (search-forward "John King")
      (overlay-put (make-overlay (- (point) 4) (point)) 'secret t)
      (search-forward "Last")
      (put-text-property (match-beginning 0) (point) 'personality 'inaudible)
      (goto-char (point-min))
      (let* ((row (emacsvox-notmuch-format-search-result result))
             (first (string-search "King" row))
             (second (string-search "King" row (1+ first))))
        (should-not (get-text-property first 'emacsvox-aural--password-source row))
        (should (get-text-property second 'emacsvox-aural--password-source row))
        (should (string-search "shortened" row))
        (should-not (get-text-property (string-search "Orchard" row) 'personality row))))))

(ert-deftest emacsvox-notmuch-search-result-fields-are-configurable ()
  "Search-result fields can be reordered and omitted."
  (let ((emacsvox-notmuch-search-result-fields '(subject authors))
        (emacsvox-notmuch-search-field-separator " / "))
    (should
     (equal
      (substring-no-properties
       (emacsvox-notmuch-format-search-result
        emacsvox-notmuch-test--search-result))
      "Project update / Alice Smith, Bob Jones"))))

(ert-deftest emacsvox-notmuch-automatic-field-defaults-are-explicit ()
  "Automatic mail fields have documented character and UTF-8 byte budgets."
  (should (= emacsvox-notmuch-automatic-field-character-limit 256))
  (should (= emacsvox-notmuch-automatic-field-byte-limit 1024))
  (should (= emacsvox-notmuch-automatic-total-character-limit 1000))
  (should (= emacsvox-notmuch-automatic-total-byte-limit 4096))
  (should (= emacsvox-notmuch-mime-node-limit 4096))
  (should (= emacsvox-notmuch-mime-depth-limit 64)))

(ert-deftest emacsvox-notmuch-automatic-field-character-boundary-is-exact ()
  "The character limit accepts its boundary and reports the next character."
  (let ((major-mode 'notmuch-search-mode)
        (emacsvox-notmuch-search-result-fields '(subject))
        (emacsvox-notmuch-automatic-field-byte-limit nil))
    (should
     (equal
      (substring-no-properties
       (emacsvox-notmuch-format-search-result
        (list :subject (make-string 256 ?x))))
      (make-string 256 ?x)))
    (should
     (equal
      (substring-no-properties
       (emacsvox-notmuch-format-search-result
        (list :subject (make-string 257 ?x))))
      (concat
       "… [subject shortened: 257 characters omitted; "
       "C-c C-p gives full details]")))))

(ert-deftest emacsvox-notmuch-automatic-field-byte-boundary-is-utf8 ()
  "The byte limit uses UTF-8 and never splits a multibyte character."
  (let ((major-mode 'notmuch-search-mode)
        (emacsvox-notmuch-automatic-field-character-limit nil)
        (emacsvox-notmuch-automatic-field-byte-limit 100))
    (should
     (equal
      (emacsvox-notmuch--prepare-field-text
       (make-string 50 ?é) "subject")
      (make-string 50 ?é)))
    (let ((bounded
           (emacsvox-notmuch--prepare-field-text
            (make-string 51 ?é) "subject")))
      (should
       (equal
        bounded
        (concat
         "… [subject shortened: 51 characters omitted; "
         "C-c C-p gives full details]")))
      (should
       (<= (emacsvox-notmuch--utf8-byte-length bounded) 100)))))

(ert-deftest emacsvox-notmuch-bounds-mail-before-header-transforms ()
  "Huge authors and recipients are bounded before Notmuch transforms them."
  (let ((major-mode 'notmuch-show-mode)
        (huge (make-string 200000 ?x))
        sanitize-lengths
        clean-lengths)
    (cl-letf
        (((symbol-function 'notmuch-sanitize)
          (lambda (text)
            (push (length text) sanitize-lengths)
            text))
         ((symbol-function 'notmuch-show-clean-address)
          (lambda (text)
            (push (length text) clean-lengths)
            text)))
      (emacsvox-notmuch--format-authors huge)
      (emacsvox-notmuch--format-show-field
       'from (list :headers (list :From huge))))
    (should sanitize-lengths)
    (should clean-lengths)
    (should
     (cl-every
      (lambda (length)
        (<= length emacsvox-notmuch-automatic-field-character-limit))
      sanitize-lengths))
    (should
     (cl-every
      (lambda (length)
        (<= length emacsvox-notmuch-automatic-field-character-limit))
      clean-lengths))))

(ert-deftest emacsvox-notmuch-bounds-tags-before-native-formatting ()
  "Huge tag strings never reach Notmuch's formatter in full."
  (let* ((major-mode 'notmuch-search-mode)
         (huge (make-string 200000 ?t))
         (result
          (list :tags (list "inbox" huge)
                :orig-tags (list "inbox" huge)))
         calls)
    (cl-letf
        (((symbol-function 'notmuch-tag-format-tags)
          (lambda (tags orig-tags &optional _face)
            (push (list tags orig-tags) calls)
            (string-join tags " "))))
      (let ((formatted
             (substring-no-properties
              (emacsvox-notmuch--format-tags result nil))))
        (should (string-match-p "tags shortened" formatted))))
    (should (= (length calls) 1))
    (dolist (tag (append (caar calls) (cadar calls)))
      (should (< (length tag) 200000)))))

(ert-deftest emacsvox-notmuch-bounds-custom-formatter-output ()
  "A custom field cannot bypass automatic Notmuch presentation limits."
  (let ((major-mode 'notmuch-search-mode)
        (emacsvox-notmuch-search-result-fields
         (list (lambda (_result) (make-string 200000 ?c)))))
    (let ((summary
           (substring-no-properties
            (emacsvox-notmuch-format-search-result nil))))
      (should
       (<=
        (length summary)
        emacsvox-notmuch-automatic-field-character-limit))
      (should (string-match-p "custom field shortened" summary)))))

(ert-deftest emacsvox-notmuch-total-budget-preserves-semantic-actions ()
  "Total text truncation leaves structured status facts and cues intact."
  (let* ((major-mode 'notmuch-search-mode)
         (emacsvox-notmuch-search-result-fields '(subject))
         (emacsvox-notmuch-automatic-total-character-limit 120)
         (result
          (list :subject (string-join (make-list 600 "word") " ")
                :tags '("unread" "flagged")))
         captured)
    (cl-letf
        (((symbol-function 'emacsvox-aural-submit)
          (lambda (content &rest arguments)
            (setq captured (cons content arguments)))))
      (emacsvox-notmuch-speak-search-result result))
    (pcase-let ((`(,content . ,arguments) captured))
      (should (<= (length content) 120))
      (should (string-match-p "shortened" content))
      (should
       (equal
        (plist-get (plist-get arguments :facts) :states)
        '(unread flagged)))
      (should
       (equal
        (mapcar
         #'emacsvox-aural-compatibility-action-value
         (plist-get arguments :compatibility-actions))
        '(mail-unread mark-object))))))

(ert-deftest emacsvox-notmuch-tag-truncation-never-creates-status-word ()
  "Truncation drops a long tag whole instead of speaking a status-like prefix."
  (let* ((major-mode 'notmuch-search-mode)
         (emacsvox-notmuch-search-result-fields '(tags))
         (status-like (concat "unread" (make-string 200000 ?x)))
         (result
          (list :tags (list "unread" "flagged" status-like)
                :orig-tags (list "unread" "flagged" status-like)))
         (summary
          (substring-no-properties
           (emacsvox-notmuch-format-search-result result))))
    (should (string-match-p "tags shortened" summary))
    (should-not (string-match-p "unreadx" summary))
    (should-not (string-match-p "flagged" summary))))

(ert-deftest emacsvox-notmuch-explicit-search-details-are-untruncated ()
  "C-c C-p inspection speaks the full configured Search fields."
  (let* ((major-mode 'notmuch-search-mode)
         (emacsvox-notmuch-search-result-fields '(subject))
         (subject (make-string 2000 ?s))
         (result (list :subject subject))
         spoken)
    (cl-letf
        (((symbol-function 'emacsvox-aural-submit)
          (lambda (content &rest _arguments)
            (push (substring-no-properties content) spoken))))
      (emacsvox-notmuch-speak-search-result result)
      (emacsvox-notmuch-speak-search-details result))
    (setq spoken (nreverse spoken))
    (should (< (length (car spoken)) (length subject)))
    (should (string-match-p "shortened" (car spoken)))
    (should (equal (cadr spoken) subject))))

(ert-deftest emacsvox-notmuch-search-details-have-manual-binding ()
  "Search exposes complete current-result details on C-c C-p."
  (should
   (eq
    (lookup-key notmuch-search-mode-map (kbd "C-c C-p"))
    #'emacsvox-notmuch-speak-search-details)))

(ert-deftest emacsvox-notmuch-search-status-uses-icons-not-words ()
  "Configured status tags play icons and remain out of speech."
  (let ((status-actions
         (symbol-function
          'emacsvox-notmuch--status-compatibility-actions))
        events)
    (cl-letf (((symbol-function
                'emacsvox-notmuch--status-compatibility-actions)
               (lambda (&rest arguments)
                 (let ((actions (apply status-actions arguments)))
                   (dolist (action actions)
                     (push
                      (list
                       'icon
                       (emacsvox-aural-compatibility-action-value action))
                      events))
                   actions)))
              ((symbol-function 'tts-speak)
               (lambda (text)
                 (push
                  (list 'speak (substring-no-properties text))
                  events))))
      (emacsvox-notmuch-speak-search-result
       emacsvox-notmuch-test--search-result))
    (should
     (equal
      (nreverse events)
      '((icon mail-unread)
        (icon mark-object)
        (speak
         "Alice Smith, Bob Jones, Project update, yesterday, 2 of 5, inbox work"))))))

(ert-deftest emacsvox-notmuch-formats-semantic-show-message ()
  "Show messages use configurable semantic fields and distinct faces."
  (let* ((summary
          (emacsvox-notmuch-format-show-message
           emacsvox-notmuch-test--show-message))
         (plain (substring-no-properties summary)))
    (should
     (equal
      plain
      (concat
       "Alice Smith <alice@example.com>, today, "
       "Bart Bunting <bart@example.com>, "
       "Project Team <team@example.com>, inbox, 2 attachments")))
    (should-not (string-match-p "unread\\|flagged" plain))
    (dolist
        (expectation
         '(("Alice Smith" . emacsvox-notmuch-message-from)
           ("today" . emacsvox-notmuch-message-date)
           ("Bart Bunting" . emacsvox-notmuch-message-to)
           ("Project Team" . emacsvox-notmuch-message-cc)
           ("2 attachments" . emacsvox-notmuch-message-attachments)))
      (should
       (eq
        (get-text-property
         (string-match (car expectation) summary)
         'face summary)
        (cdr expectation))))))

(ert-deftest emacsvox-notmuch-show-message-fields-are-configurable ()
  "Show-message fields can be reordered and include the subject."
  (let ((emacsvox-notmuch-show-message-fields '(subject from))
        (emacsvox-notmuch-show-field-separator " / "))
    (should
     (equal
      (substring-no-properties
       (emacsvox-notmuch-format-show-message
        emacsvox-notmuch-test--show-message))
      "Project update / Alice Smith <alice@example.com>"))))

(ert-deftest emacsvox-notmuch-show-fields-have-distinct-voices ()
  "Each semantic show-message face has an independent voice mapping."
  (dolist
      (mapping
       '((emacsvox-notmuch-message-from . voice-lighten)
         (emacsvox-notmuch-message-subject . voice-bolden)
         (emacsvox-notmuch-message-date . voice-monotone)
         (emacsvox-notmuch-message-to . voice-brighten)
         (emacsvox-notmuch-message-cc . voice-smoothen)
         (emacsvox-notmuch-message-attachments . voice-annotate)))
    (should
     (eq
      (voice-setup-get-voice-for-face (car mapping))
      (cdr mapping)))))

(ert-deftest emacsvox-notmuch-show-status-uses-icons-not-words ()
  "Message status uses auditory icons and stays out of spoken tags."
  (let ((status-actions
         (symbol-function
          'emacsvox-notmuch--status-compatibility-actions))
        events)
    (cl-letf (((symbol-function
                'emacsvox-notmuch--status-compatibility-actions)
               (lambda (&rest arguments)
                 (let ((actions (apply status-actions arguments)))
                   (dolist (action actions)
                     (push
                      (list
                       'icon
                       (emacsvox-aural-compatibility-action-value action))
                      events))
                   actions)))
              ((symbol-function 'tts-speak)
               (lambda (text)
                 (push
                  (list 'speak (substring-no-properties text))
                  events))))
      (emacsvox-notmuch-speak-show-message
       emacsvox-notmuch-test--show-message))
    (should
     (equal
      (nreverse events)
      '((icon mail-unread)
        (icon mark-object)
        (icon mail-has-attachment)
        (speak
         "Alice Smith <alice@example.com>, today, Bart Bunting <bart@example.com>, Project Team <team@example.com>, inbox, 2 attachments"))))))

(ert-deftest emacsvox-notmuch-open-feedback-interrupts-the-main-lane ()
  "Entering a Notmuch view is foreground speech with lane interruption."
  (with-temp-buffer
    (setq major-mode 'notmuch-search-mode)
    (let (submission)
      (cl-letf
          (((symbol-function 'emacsvox-notmuch--view-summary)
            (lambda () "inbox, 3 threads"))
           ((symbol-function 'emacsvox-notmuch--submit-text-feedback)
            (lambda (&rest arguments) (setq submission arguments))))
        (emacsvox-notmuch--open-feedback))
      (should (eq (nth 4 submission) 'replaceable))
      (should (eq (nth 5 submission) 'lane)))))

(ert-deftest emacsvox-notmuch-message-entry-interrupts-the-main-lane ()
  "Entering a Notmuch message remains interruptible foreground speech."
  (with-temp-buffer
    (setq major-mode 'notmuch-show-mode)
    (emacsvox-notmuch-test--insert-rendered-show-message "entry" t)
    (goto-char (point-min))
    (let (submission)
      (cl-letf
          (((symbol-function 'emacsvox-notmuch--move-to-message-body) #'ignore)
           ((symbol-function 'notmuch-show-get-message-properties)
            (lambda () emacsvox-notmuch-test--show-message))
           ((symbol-function 'emacsvox-notmuch--landed-body-line)
            (lambda () "Message body"))
           ((symbol-function 'emacsvox-notmuch--submit-show-message)
            (lambda (&rest arguments) (setq submission arguments))))
        (emacsvox-notmuch--show-feedback))
      (should (eq (nth 5 submission) 'replaceable))
      (should (eq (nth 6 submission) 'lane)))))

(ert-deftest emacsvox-notmuch-landed-message-speaks-first-body-line ()
  "Landing on a message speaks its summary followed by visible body text."
  (with-temp-buffer
    (setq major-mode 'notmuch-show-mode)
    (insert "Body separator\n  Message body\nSecond body line\n")
    (goto-char (point-min))
    (put-text-property (point) (1+ (point)) :notmuch-message-properties '(:message-visible t))
    (let (spoken)
      (cl-letf
          (((symbol-function 'notmuch-show-message-extent)
           (lambda () (cons (point-min) (point-max))))
           ((symbol-function
             'emacsvox-notmuch--status-compatibility-actions)
            #'ignore)
           ((symbol-function 'tts-speak)
            (lambda (text) (setq spoken text))))
        (emacsvox-notmuch--speak-landed-message
         emacsvox-notmuch-test--show-message))
      (should
       (string-suffix-p
        "\n  Message body"
        (substring-no-properties spoken)))
      (should-not
       (string-match-p
        "Second body line"
        (substring-no-properties spoken)))
      (should (= (point) (point-min))))))

(ert-deftest emacsvox-notmuch-limits-body-copy-before-source-preparation ()
  "A huge landed body line is copied only up to the per-field ingress budget."
  (with-temp-buffer
    (setq major-mode 'notmuch-show-mode)
    (insert "Body separator\n" (make-string 200000 ?b) "\n")
    (goto-char (point-min))
    (put-text-property (point) (1+ (point)) :notmuch-message-properties '(:message-visible t))
    (let ((source-substring
           (symbol-function 'emacsvox-aural-source-substring))
          copied
          line)
      (cl-letf
          (((symbol-function 'notmuch-show-message-extent)
            (lambda () (cons (point-min) (point-max))))
           ((symbol-function 'emacsvox-aural-source-substring)
            (lambda (start end &optional buffer)
              (setq copied (- end start))
              (funcall source-substring start end buffer))))
        (setq line
              (substring-no-properties
               (emacsvox-notmuch--landed-body-line))))
      (should
       (<= copied emacsvox-notmuch-automatic-field-character-limit))
      (should
       (equal
        line
        (concat
         "… [body line shortened: 200000 characters omitted; "
         "C-c C-p gives full details]"))))))

(ert-deftest emacsvox-notmuch-space-from-search-reads-opening-page ()
  "Search Return and consecutive Spaces cover a rendered message from line one."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (notmuch-search-mode)
      (let* ((subject "Paging regression")
             (body (mapconcat (lambda (n) (format "Paragraph %03d." n))
                              (number-sequence 1 180) "\n"))
             (msg (list :id "newsletter" :match t :tags '("inbox") :date_relative "today"
                        :headers (list :From "Reader" :Subject subject)
                        :body (list (list :id 1 :content-type "text/plain" :content body))))
             (notmuch-show-mark-read-tags nil)
             (inhibit-read-only t)
             show spoken)
        (emacsvox-notmuch-test--insert-search-result
         subject (list :thread "thread" :subject subject))
        (goto-char (point-min))
        (unwind-protect
            (cl-letf (((symbol-function 'notmuch--run-show)
                       (lambda (&rest _) (list (list (list msg)))))
                      ((symbol-function 'emacsvox-aural-submit)
                       (lambda (text &rest _) (setq spoken text))))
              (call-interactively (key-binding (kbd "RET")))
              (should (eq major-mode 'notmuch-show-mode))
              (setq show (current-buffer))
              (should (string-match-p "Paragraph 001" spoken))
              ;; Marking a message read redraws its sender line after entry.
              (notmuch-show-set-tags '("inbox" "seen"))
              (redisplay t)
              (let ((start (window-start)) (end (window-end)))
                (call-interactively (key-binding " "))
                (should (= start (window-start)))
                (should (string-match-p "Paragraph 002" spoken))
                (should-not (string-match-p "Paragraph 001" spoken))
                (should (string-suffix-p
                         (buffer-substring-no-properties (- end 8) end) spoken))
                (call-interactively (key-binding " "))
                (redisplay t)
                (should (< start (window-start)))
                (should (<= (window-start) end))
                (should (< end (window-end)))))
          (when (buffer-live-p show) (kill-buffer show)))))))

(ert-deftest emacsvox-notmuch-space-includes-a-shortened-or-unspoken-first-line ()
  "Space includes the first body line after a shortened preview or archive."
  (dolist (entry '(short-preview archive))
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (notmuch-show-mode)
        (emacsvox-notmuch-test--insert-quote-mail
         "Destination" '((:id 1 :content-type "text/plain" :content "First body line.\nSecond body line.")))
        (goto-char (point-min))
        (let ((emacsvox-notmuch-automatic-total-character-limit 12)
              (emacsvox-notmuch-show-message-fields '(subject)) spoken)
          (cl-letf (((symbol-function 'emacsvox-aural-submit)
                     (lambda (text &rest _) (push text spoken))))
            (if (eq entry 'archive)
                (emacsvox-notmuch--archive-feedback 'thread nil 'changed t)
              (emacsvox-notmuch--show-feedback))
            (should-not (string-match-p "First body line" (car spoken)))
            (call-interactively (key-binding " "))
            (should (string-match-p "First body line\\.\n *Second body line" (car spoken)))))))))

(ert-deftest emacsvox-notmuch-space-reads-complete-graphical-pages ()
  "Consecutive Space commands submit all visible prose under either limit."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (setq major-mode 'notmuch-show-mode)
      (use-local-map notmuch-show-mode-map)
      (dotimes (line 300)
        (insert (format "Line %03d. “This passage continues” — " line)
                (propertize "[folded]" 'invisible t)
                "here, after the quotation.\n"))
      (put-text-property (point-min) (point-max) :notmuch-message-extent
                         (cons (point-min) (point-max)))
      (put-text-property (point-min) (1+ (point-min))
                         :notmuch-message-properties '(:id "newsletter"))
      (goto-char (point-min))
      (set-window-start nil (point))
      (redisplay t)
      (dolist (limits '((128 nil) (nil 256)))
        (let ((emacsvox-notmuch-automatic-total-character-limit (car limits))
              (emacsvox-notmuch-automatic-total-byte-limit (cadr limits))
              (old-start (window-start))
              (old-end (window-end))
              submissions)
          (cl-letf (((symbol-function 'emacsvox-aural-submit)
                     (lambda (text &rest _) (push text submissions))))
            (call-interactively (key-binding (kbd "SPC"))))
          (redisplay t)
          (let* ((start (window-start))
                 (end (window-end))
                 (expected (string-replace
                            "[folded]" ""
                            (buffer-substring-no-properties start end))))
            (should (< old-start start))
            (should (<= start old-end))
            (should (< old-end end))
            (should (> (length expected) 128))
            (should (> (string-bytes expected) 256))
            (should (equal submissions (list expected)))))))))

(ert-deftest emacsvox-notmuch-show-position-speaks-ordinal-and-details ()
  "The manual position report combines thread position and message details."
  (with-temp-buffer
    (setq major-mode 'notmuch-show-mode)
    (let ((current-id "second")
          iterated-id
          events)
      (cl-letf (((symbol-function 'notmuch-show-get-message-id)
                 (lambda (&optional _bare) (or iterated-id current-id)))
                ((symbol-function 'notmuch-show-mapc)
                 (lambda (function)
                   (dolist (message-id '("first" "second" "third"))
                     (setq iterated-id message-id)
                     (funcall function))
                   (setq iterated-id nil)))
                ((symbol-function 'notmuch-show-get-message-properties)
                 (lambda () emacsvox-notmuch-test--show-message))
                ((symbol-function
                  'emacsvox-notmuch--status-compatibility-actions)
                 (lambda (&rest _)
                   (push '(status-icons) events)
                   nil))
                ((symbol-function 'tts-speak)
                 (lambda (text)
                   (push
                    (list 'speak (substring-no-properties text))
                    events))))
        (should
         (equal
          (substring-no-properties
           (emacsvox-notmuch-speak-show-position))
          (concat
           "Message 2 of 3, Alice Smith <alice@example.com>, today, "
           "Bart Bunting <bart@example.com>, "
           "Project Team <team@example.com>, inbox, 2 attachments"))))
      (should
       (equal
        (nreverse events)
        '((status-icons)
          (speak
           "Message 2 of 3, Alice Smith <alice@example.com>, today, Bart Bunting <bart@example.com>, Project Team <team@example.com>, inbox, 2 attachments")))))))

(ert-deftest emacsvox-notmuch-show-position-has-manual-binding ()
  "The thread-position report has one explicit Notmuch Show binding."
  (should
   (eq
    (lookup-key notmuch-show-mode-map (kbd "C-c C-p"))
    #'emacsvox-notmuch-speak-show-position)))

(defconst emacsvox-notmuch-test--attachment
  '(:id 2
    :content-type "application/pdf"
    :computed-type "application/pdf"
    :content-length 59096
    :filename "report.pdf")
  "Representative Notmuch attachment used by part-feedback tests.")

(ert-deftest emacsvox-notmuch-formats-semantic-attachment ()
  "Attachment descriptions include name, MIME type, size, and voice."
  (let ((description
         (emacsvox-notmuch-format-part
          emacsvox-notmuch-test--attachment)))
    (should
     (equal
      (substring-no-properties description)
      "Attachment report.pdf, application/pdf, 58 KiB"))
    (should
     (eq
      (get-text-property 0 'face description)
      'emacsvox-notmuch-message-attachments))))

(ert-deftest emacsvox-notmuch-part-distinguishes-encoded-sizes ()
  "Notmuch reports size before decoding.  The same file can have different counts."
  (pcase-dolist (`(,encoding ,bytes ,expected)
                 '(("base64" 410 "410 B encoded")
                   ("QUOTED-PRINTABLE" 927 "927 B encoded")
                   ("7bit" 301 "301 B") ("8bit" 301 "301 B")
                   (nil 301 "301 B")))
    (should
     (equal (emacsvox-notmuch-format-part
             (list :filename "sample.bin" :content-length bytes
                   :content-transfer-encoding encoding))
            (concat "Attachment sample.bin, " expected)))))

(ert-deftest emacsvox-notmuch-automatic-part-filename-is-bounded ()
  "Automatic part feedback identifies a shortened hostile filename explicitly."
  (let* ((major-mode 'notmuch-show-mode)
         (filename (make-string 200000 ?f))
         (part (list :filename filename :content-type "application/pdf"))
         (automatic
          (substring-no-properties (emacsvox-notmuch-format-part part)))
         (full
          (let ((emacsvox-notmuch--automatic-presentation-p nil))
            (substring-no-properties
             (emacsvox-notmuch-format-part part)))))
    (should (string-match-p "filename shortened: 200000" automatic))
    (should (< (length automatic) (length filename)))
    (should (string-search filename full))))

(ert-deftest emacsvox-notmuch-show-inspection-reads-message-details-in-prose ()
  "Rendered MIME metadata covering body text does not make it a part control."
  (with-temp-buffer
    (notmuch-show-mode)
    (emacsvox-notmuch-test--insert-quote-mail
     "Newsletter" '((:id 1 :content-type "text/plain" :content "Middle of the article.")))
    (emacsvox-notmuch-test--find-text "Middle")
    (should (get-text-property (point) :notmuch-part))
    (let ((emacsvox-notmuch-show-message-fields '(subject)) spoken)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (content &rest _) (setq spoken content))))
        (call-interactively (key-binding (kbd "C-c C-p"))))
      (should (equal spoken "Message 1 of 1, Newsletter")))))

(ert-deftest emacsvox-notmuch-show-inspection-reveals-full-part-filename ()
  "C-c C-p on a MIME part bypasses automatic filename truncation."
  (with-temp-buffer
    (setq major-mode 'notmuch-show-mode)
    (let* ((filename (make-string 2000 ?f))
           (part (list :filename filename :content-type "application/pdf"))
           spoken)
      (insert-text-button "attachment" 'type 'notmuch-show-part-button-type)
      (put-text-property (point-min) (point-max) :notmuch-part part)
      (goto-char (point-min))
      (cl-letf
          (((symbol-function 'notmuch-show-get-message-properties)
            (lambda () emacsvox-notmuch-test--show-message))
           ((symbol-function 'emacsvox-notmuch--show-message-position)
            (lambda () '(1 . 1)))
           ((symbol-function 'emacsvox-aural-submit)
            (lambda (content &rest _arguments)
              (setq spoken (substring-no-properties content)))))
        (emacsvox-notmuch-speak-show-position))
      (should (string-search filename spoken))
      (should-not (string-match-p "shortened" spoken)))))

(ert-deftest emacsvox-notmuch-show-button-navigation-describes-attachment ()
  "TAB navigation gives attachment-specific semantic feedback."
  (with-temp-buffer
    (insert-text-button "[ report.pdf: application/pdf ]"
                        'type 'notmuch-show-part-button-type)
    (put-text-property
     (point-min) (point-max)
     :notmuch-part emacsvox-notmuch-test--attachment)
    (goto-char (point-min))
    (let ((ems--interactive-fn-name 'notmuch-show-next-button)
          events)
      (cl-letf
          (((symbol-function 'emacsvox-aural-submit)
            (emacsvox-test--notmuch-submission-recorder
             (lambda (event) (push event events)))))
        (emacsvox--advice-notmuch-show-next-button-after))
      (should
       (equal
        (nreverse events)
        '((icon item)
          (speak
           "Attachment report.pdf, application/pdf, 58 KiB")))))))

(defconst emacsvox-notmuch-test--html-table
  '(table nil
          (tr nil (td nil (div nil (b nil "Number")))
              (td nil (b nil "Issue")) (td nil (strong nil "Solution")))
          (tr nil (td nil "1")
              (td nil "A long description that wraps over several displayed lines in a narrow window.")
              (td nil (a ((href . "https://example.invalid/details")) "Read details")))
          (tr nil (td nil "2") (td nil "Another issue") (td nil "")))
  "Synthetic mail table with Word-style headers, wrapping, a link and a blank.")

(defun emacsvox-notmuch-test--render-table (&optional dom fonts)
  "Render synthetic mail DOM, optionally using graphical FONTS."
  (unless (derived-mode-p 'notmuch-show-mode)
    (notmuch-show-mode))
  (let ((shr-width 42) (shr-use-fonts fonts) (shr-inhibit-images t)
        (inhibit-read-only t))
    (shr-insert-document
     `(div nil (p nil "Before the table")
           ,(copy-tree (or dom emacsvox-notmuch-test--html-table))
           (p nil "After the table"))))
  (goto-char (or (text-property-not-all (point-min) (point-max) 'emacsvox-shr-table nil)
                 (point-min))))

(ert-deftest emacsvox-notmuch-html-table-logical-navigation ()
  "Wrapped mail cells share entry, complete reading, copying and native actions."
  (save-window-excursion
    (with-temp-buffer
      (emacsvox-notmuch-test--render-table)
      (let ((before (buffer-string))
            (emacsvox-table-reader-activation nil)
            (emacsvox-table-reader-mode-preferences nil)
            (emacsvox-table-reader--command-tick nil)
            (emacsvox-table-reader--suspended nil)
            spoken)
        (cl-letf (((symbol-function 'emacsvox-aural-submit)
                   (lambda (text &rest _) (push text spoken))))
          (emacsvox-table-reader--automatic-entry)
          (should emacsvox-table-reader-mode)
          (should (string-prefix-p "Table reading." (car spoken)))
          (dolist (key '("TAB" "<backtab>" "RET"))
            (should (eq (key-binding (kbd key))
                        (let ((emacsvox-table-reader-mode nil)) (key-binding (kbd key))))))
          (emacsvox-table-reader-next-row-cell 1)
          (emacsvox-table-reader-next-column 1)
          (should (string-match-p "narrow window" (car spoken)))
          (should (string-match-p "Issue" (car spoken)))
          (let* ((cell (emacsvox-shr--table-snapshot))
                 (position (point))
                 (next (next-single-property-change
                        (point) 'emacsvox-shr-table-cell nil (cdr (plist-get cell :region)))))
            ;; Point in a later wrapped fragment still identifies the same cell.
            (goto-char next)
            (while (and (< (point) (cdr (plist-get cell :region)))
                        (not (equal (get-text-property (point) 'emacsvox-shr-table-cell) '(1 1))))
              (goto-char (next-single-property-change
                          (point) 'emacsvox-shr-table-cell nil (cdr (plist-get cell :region)))))
            (should (> (point) position))
            (should (equal (plist-get (emacsvox-shr--table-snapshot) :data)
                           (plist-get cell :data))))
          (emacsvox-table-reader-next-row-cell 1)
          (emacsvox-table-reader-next-column 1)
          (should (string-prefix-p "blank" (car spoken)))
          (let ((origin (point)))
            (call-interactively (key-binding (kbd "C-M-<down>")))
            (should (= origin (point)))
            (should emacsvox-table-reader-mode)
            (should (equal (car spoken) "Last row of table.")))
          (emacsvox-table-reader-mode -1)
          (emacsvox-table-reader--automatic-entry)
          (should-not emacsvox-table-reader-mode)
          (goto-char (point-min))
          (emacsvox-table-reader--automatic-entry)
          (goto-char (text-property-not-all (point-min) (point-max) 'emacsvox-shr-table nil))
          (emacsvox-table-reader--automatic-entry)
          (should emacsvox-table-reader-mode)
          (let ((current-prefix-arg 20))
            (call-interactively (key-binding (kbd "C-M-<down>"))))
          (call-interactively (key-binding (kbd "<down>")))
          (should-not emacsvox-table-reader-mode)
          (should (looking-at "After the table")))
        (should (equal before (buffer-string)))))))

(ert-deftest emacsvox-notmuch-html-table-rejects-layout-and-merged-cells ()
  "Layout tables and ambiguous spans never acquire automatic reader keys."
  ;; EWW installs its own SHR wrappers; both integrations must coexist.
  (require 'emacsvox-eww)
  (dolist (kind '(layout no-header rowspan colspan))
    (with-temp-buffer
      (let ((dom (copy-tree emacsvox-notmuch-test--html-table)))
        (pcase kind
          ('layout (dom-set-attribute dom 'role "presentation"))
          ('no-header (setf (nth 2 dom) '(tr nil (td nil "One") (td nil "Two") (td nil "Three"))))
          (_ (dom-set-attribute (car (dom-by-tag dom 'td)) kind "2")))
        (emacsvox-notmuch-test--render-table dom)
        (should-not (text-property-not-all (point-min) (point-max) 'emacsvox-shr-table nil))))))

(ert-deftest emacsvox-notmuch-html-table-policy-hidden-and-rerender ()
  "Explicit policies, hidden mail and replacement renders preserve reader ownership."
  (with-temp-buffer
    (emacsvox-notmuch-test--render-table)
    (let ((emacsvox-table-reader-activation 'on-demand)
          (emacsvox-table-reader--command-tick nil))
      (emacsvox-table-reader--automatic-entry)
      (should-not emacsvox-table-reader-mode))
    (let ((cell (emacsvox-shr--table-snapshot))
          (inhibit-read-only t))
      (put-text-property (point-min) (point-max) 'invisible t)
      (should-not (emacsvox-shr--table-snapshot))
      (remove-text-properties (point-min) (point-max) '(invisible nil))
      (cl-letf (((symbol-function 'emacsvox-aural-submit) #'ignore))
        (emacsvox-table-reader-mode 1)
        (erase-buffer)
        (should-not emacsvox-table-reader-mode)
        (emacsvox-notmuch-test--render-table)
        (should (equal (plist-get cell :rows) (plist-get (emacsvox-shr--table-snapshot) :rows)))
        (emacsvox-table-reader--automatic-entry)
        (should-not emacsvox-table-reader-mode)))))

(ert-deftest emacsvox-notmuch-html-table-displayed-index-survives-motion-only ()
  (with-temp-buffer
    (emacsvox-notmuch-test--render-table)
    (let ((build (symbol-function 'emacsvox-shr--displayed-table)) (calls 0))
      (cl-letf (((symbol-function 'emacsvox-shr--displayed-table)
                 (lambda (&rest args) (cl-incf calls) (apply build args))))
        (let* ((table (emacsvox-shr--table-snapshot))
               (positions (plist-get table :positions)))
          (goto-char (nth 4 positions))
          (should (= 1 (plist-get (emacsvox-shr--table-snapshot) :row-index)))
          (should (= 1 calls))
          (save-restriction
            (narrow-to-region (nth 3 positions) (point-max))
            (should-not (emacsvox-shr--table-snapshot)))
          (should (emacsvox-shr--table-snapshot))
          (let ((inhibit-read-only t))
            (save-excursion (goto-char (point-min)) (insert "Prefix")))
          (should (= (+ 6 (car positions))
                     (car (plist-get (emacsvox-shr--table-snapshot) :positions))))
          (should (= 4 calls)))))))

(ert-deftest emacsvox-notmuch-html-table-submission-resolves ()
  "Table movement resolves a native, audible foreground mail presentation."
  (let (arguments)
    (cl-letf (((symbol-function 'emacsvox-aural-submit)
               (lambda (_text &rest args) (setq arguments args))))
      (emacsvox-notmuch--table-submit "Example cell" 'navigation 'cell 'item))
    (let* ((facts (plist-get arguments :facts))
           (context (list :module (plist-get arguments :module)
                          :mode 'notmuch-show-mode :occasion 'navigation))
           (plan (emacsvox-aural-resolve-active facts context)))
      (should (emacsvox-aural-content-style-speak
               (emacsvox-aural-render-plan-content plan)))
      (should (emacsvox-aural-compile-plan plan facts context)))))

(ert-deftest emacsvox-notmuch-html-table-rulers-nesting-and-cache ()
  "Rulers preserve cells; nested and cached layout tables stay outside reading."
  (dolist (ruler '(nil ?-))
    (with-temp-buffer
      (let ((shr-table-horizontal-line ruler))
        (emacsvox-notmuch-test--render-table)
        (let ((cell (emacsvox-shr--table-snapshot)))
          ;; Ruler lines themselves have no cell; reach the first actual cell.
          (unless cell
            (forward-line 1)
            (setq cell (emacsvox-shr--table-snapshot)))
          (should (= (length (plist-get cell :positions)) 9))
          (should (= (plist-get cell :row-count) 3))))))
  (with-temp-buffer
    (emacsvox-notmuch-test--render-table
     `(table ((role . "presentation"))
             (tr nil (td nil ,(copy-tree emacsvox-notmuch-test--html-table)))))
    (should-not (emacsvox-shr--table-snapshot)))
  (with-temp-buffer
    (let ((dom (copy-tree emacsvox-notmuch-test--html-table))
          (shr-use-fonts nil))
      (dom-set-attribute dom 'role "presentation")
      (dotimes (_ 2)
        (erase-buffer)
        (shr-insert-document dom)
        (should-not (text-property-not-all (point-min) (point-max) 'emacsvox-shr-table nil))))))

(ert-deftest emacsvox-notmuch-html-table-graphical-wrapped-cells ()
  "Real proportional-font mail tables retain cell geometry and reader keys."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-eww)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (emacsvox-notmuch-test--render-table nil t)
      (redisplay t)
      (let* ((cell (emacsvox-shr--table-snapshot))
             (positions (plist-get cell :positions))
             (emacsvox-table-reader--command-tick nil)
             (emacsvox-table-reader-activation 'automatic)
             spoken)
        (should (= (length positions) 9))
        (dolist (position positions)
          (should (pos-visible-in-window-p position (selected-window) t)))
        (let ((left (posn-x-y (posn-at-point (nth 4 positions))))
              (right (posn-x-y (posn-at-point (nth 5 positions)))))
          (should (< (car left) (car right)))
          (should (= (cdr left) (cdr right))))
        (cl-letf (((symbol-function 'emacsvox-aural-submit)
                   (lambda (text &rest _) (push text spoken))))
          (goto-char (nth 4 positions))
          (run-hooks 'post-command-hook)
          (should emacsvox-table-reader-mode)
          (should (string-match-p "narrow window" (car spoken)))
          (let ((move (key-binding (kbd "C-M-<right>"))))
            (funcall-interactively move 1))
          (should (string-match-p "Read details" (car spoken)))
          (should (eq (key-binding (kbd "TAB")) #'notmuch-show-next-button))
          (funcall-interactively (key-binding (kbd "C-M-<down>")) 1)
          (should (string-prefix-p "blank" (car spoken)))
          (call-interactively (key-binding "q"))
          (run-hooks 'post-command-hook)
          (should-not emacsvox-table-reader-mode)
          (should (eq (key-binding "r") #'notmuch-show-reply-sender)))))))

(ert-deftest emacsvox-notmuch-show-html-link-navigation-speaks-label ()
  "Both directions preserve link styling and reach adjacent MIME controls."
  (require 'shr)
  (save-window-excursion
    (with-temp-buffer
      (setq major-mode 'notmuch-show-mode)
      (use-local-map notmuch-show-mode-map)
      (insert "Before the links\n")
      (let ((shr-width 80) (shr-use-fonts nil))
        (shr-insert-document
         '(div nil
               (a ((href . "https://example.invalid/reset")) "Reset password")
               " and "
               (a ((href . "https://example.invalid/help")) "Help"))))
      (goto-char (point-max))
      (insert "\n")
      (put-text-property (point-min) (point-max) :notmuch-part
                         '(:content-type "text/html" :content-length 41984))
      (let ((start (point)))
        (notmuch-show-insert-part-header
         2 "application/pdf" "application/pdf" "report.pdf")
        (put-text-property start (point) :notmuch-part
                           emacsvox-notmuch-test--attachment))
      (when (display-graphic-p)
        (switch-to-buffer (current-buffer))
        (redisplay t))
      (goto-char (point-min))
      (dolist (step '(("TAB" "Reset password") ("TAB" "Help")
                      ("TAB" attachment) ("<backtab>" "Help")
                      ("<backtab>" "Reset password")))
        (let* ((command (key-binding (kbd (car step))))
               (expected (cadr step))
               (ems--interactive-fn-name command)
               styled events)
          (should (eq command (if (equal (car step) "TAB")
                                  'notmuch-show-next-button
                                'notmuch-show-previous-button)))
          (cl-letf (((symbol-function 'emacsvox-aural-submit)
                     (lambda (content &rest arguments)
                       (setq styled content)
                       (apply (emacsvox-test--notmuch-submission-recorder
                               (lambda (event) (push event events)))
                              content arguments)))
                    ((symbol-function 'emacsvox-icon)
                     (lambda (icon) (push (list 'icon icon) events)))
                    ((symbol-function 'emacsvox-speak-region)
                     (lambda (start end)
                       (setq styled (buffer-substring start end))
                       (push (list 'speak (substring-no-properties styled)) events))))
            (call-interactively command))
          (if (eq expected 'attachment)
              (should (equal (nreverse events)
                             '((icon item)
                               (speak "Attachment report.pdf, application/pdf, 58 KiB"))))
            (should (equal (nreverse events) (list (list 'speak expected))))
            (should (memq 'shr-link (ensure-list (get-text-property 0 'face styled))))))))))

(ert-deftest emacsvox-notmuch-show-html-part-button-keeps-mime-description ()
  "The HTML part's own control still announces its type and size."
  (with-temp-buffer
    (notmuch-show-insert-part-header 1 "text/html" "text/html")
    (put-text-property (point-min) (point-max) :notmuch-part
                       '(:content-type "text/html" :content-length 41984))
    (goto-char (point-min))
    (let (events)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (emacsvox-test--notmuch-submission-recorder
                  (lambda (event) (push event events)))))
        (emacsvox-notmuch--speak-show-button))
      (should (equal (nreverse events)
                     '((icon button) (speak "MIME part, text/html, 41 KiB")))))))

(ert-deftest emacsvox-notmuch-show-link-label-keeps-automatic-limits ()
  "Styled link feedback remains bounded and has no leading cue."
  (with-temp-buffer
    (insert-text-button (apply #'concat (make-list 400 "word "))
                        'shr-url "https://example.invalid/"
                        'face 'shr-link)
    (goto-char (point-min))
    (let ((emacsvox-notmuch-automatic-field-character-limit 160)
          text arguments)
      (cl-letf (((symbol-function 'emacsvox-aural-submit)
                 (lambda (content &rest args)
                   (setq text content arguments args))))
        (emacsvox-notmuch--speak-show-button))
      (should (< (length text) 2000))
      (should (string-match-p "link label shortened" text))
      (should (memq 'shr-link (ensure-list (get-text-property 0 'face text))))
      (should-not (plist-get arguments :compatibility-actions)))))

(defun emacsvox-notmuch-test--insert-part-row (indent &optional body)
  "Insert a real Notmuch control with INDENT and optional BODY; return it."
  (setq major-mode 'notmuch-show-mode)
  (use-local-map notmuch-show-mode-map)
  (insert "Before\n")
  (let* ((start (point))
         (button (notmuch-show-insert-part-header
                  1 "application/pdf" "application/pdf" "report.pdf")))
    (put-text-property start (point) :notmuch-part
                       emacsvox-notmuch-test--attachment)
    (indent-rigidly start (point) indent)
    (goto-char (1- (point)))
    (insert "   ")
    (forward-char)
    (when body
      (let ((begin (point)))
        (insert body "\n")
        (button-put button 'overlay (make-overlay begin (point)))))
    button))

(ert-deftest emacsvox-notmuch-part-feedback-keeps-marks-on-the-button ()
  "Tab, position, save and view respect the marked label of this part."
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (let* ((button (emacsvox-notmuch-test--insert-part-row 2 "Contents"))
           (body (button-get button 'overlay))
           (part (get-text-property (button-start button) :notmuch-part))
           (voice-lock-mode t))
      (put-text-property (button-start button) (point-max) :notmuch-part part)
      (goto-char (button-start button))
      (search-forward "report")
      (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
      (search-forward "application")
      (put-text-property (match-beginning 0) (point) 'personality 'inaudible)
      (goto-char (point-min))
      (cl-letf (((symbol-function 'notmuch-show-get-message-properties)
                 (lambda () emacsvox-notmuch-test--show-message))
                ((symbol-function 'emacsvox-notmuch--show-message-position)
                 (lambda () '(1 . 1)))
                ((symbol-function 'notmuch-show-apply-to-current-part-handle)
                 (lambda (&rest _)
                   (should (eq (notmuch-show-get-part-properties) part))
                   'done)))
        (dolist (command '(notmuch-show-next-button emacsvox-notmuch-speak-show-position
                           notmuch-show-save-part notmuch-show-view-part))
          (pcase command
            ('notmuch-show-save-part (beginning-of-line))
            ('notmuch-show-view-part
             (goto-char (overlay-start body))
             (narrow-to-region (point) (overlay-end body))))
          (ert-info ((symbol-name command))
            (let ((out (emacsvox-test--command-output command)))
              (emacsvox-test--check-live-only out "report")
              (should (string-search ".pdf" (nth 2 out)))
              (should-not (string-search "application" (car out)))))))
      (should (buffer-narrowed-p))
      (should-not (text-properties-at 0 (plist-get part :filename)))
      (should-not (text-properties-at 0 (plist-get part :computed-type))))))

(ert-deftest emacsvox-notmuch-part-feedback-keeps-marks-on-other-buttons ()
  "A non-MIME button keeps protection from its displayed label."
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (setq major-mode 'notmuch-show-mode)
    (insert "Before\n")
    (let ((button (insert-button "Fetch cherries")))
      (overlay-put (make-overlay (+ 6 (button-start button)) (button-end button))
                   'secret t))
    (goto-char (point-min))
    (emacsvox-test--check-live-only
     (emacsvox-test--command-output 'notmuch-show-next-button) "cherries")))

(ert-deftest emacsvox-notmuch-part-save-and-overwrite-prompts-protect-the-name ()
  "Use the actual default and decline both kinds of overwrite question."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (with-temp-buffer
      (let* ((button (emacsvox-notmuch-test--insert-part-row 2))
             (folder (make-temp-file "notmuch-save" t))
             (mm-default-directory (file-name-as-directory folder))
             (file (expand-file-name "report.pdf" folder))
             (emacsvox-notmuch-automatic-field-character-limit 4)
             (emacsvox-speak-messages t)
             (inhibit-message nil)
             (use-dialog-box nil) (use-file-dialog nil)
             (last-nonmenu-event ?s))
        (unwind-protect
            (cl-letf (((symbol-function 'notmuch-show-current-part-handle)
                       (lambda (&rest _)
                         (let ((content (generate-new-buffer " *Attachment*")))
                           (with-current-buffer content (insert "Contents"))
                           (mm-make-handle content '("application/pdf") nil nil
                                           '(attachment (filename . "report.pdf")))))))
              (switch-to-buffer (current-buffer))
              (goto-char (button-start button))
              (search-forward "report")
              (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
              (let* ((unread-command-events '(?\r ?\C-g))
                     (out (emacsvox-test--command-output 'notmuch-show-save-part)))
                (should (file-exists-p file))
                (should (string-search "Saved" (car out)))
                (emacsvox-test--check-live-only out "report"))
              (write-region "Keep" nil file nil 'silent)
              (dolist (short '(nil t))
                (let* ((use-short-answers short) (y-or-n-p-use-read-key short)
                       (unread-command-events
                        (if short '(?\r ?n ?\C-g) '(?\r ?n ?o ?\r ?\C-g)))
                       (out (emacsvox-test--command-output 'notmuch-show-save-part)))
                  (emacsvox-test--check-live-only out "report")
                  (should (string-search "overwrite" (car out)))
                  (should-not (string-search "Saved" (car out)))
                  (with-temp-buffer
                    (insert-file-contents-literally file)
                    (should (equal "Keep" (buffer-string)))))))
          (delete-directory folder t))))))

(ert-deftest emacsvox-notmuch-part-save-all-keeps-marked-names-on-questions ()
  "Decline the first file and save the second under its rewritten name."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (with-temp-buffer
      (let* ((folder (make-temp-file "notmuch-save" t))
             (mm-default-directory (file-name-as-directory folder))
             (emacsvox-speak-messages t) (inhibit-message nil)
             (use-dialog-box nil) (use-file-dialog nil)
             (last-nonmenu-event ?w) (y-or-n-p-use-read-key nil)
             (mail (concat "MIME-Version: 1.0\nContent-Type: multipart/mixed; boundary=sample\n\n"
                           "--sample\nContent-Type: text/plain\n"
                           "Content-Disposition: attachment; filename=report.pdf\n\nOne\n"
                           "--sample\nContent-Type: text/plain\n"
                           "Content-Disposition: attachment; filename=-pear.txt\n\nTwo\n"
                           "--sample--\n"))
             (first (emacsvox-notmuch-test--insert-part-row 2))
             (second (notmuch-show-insert-part-header 2 "text/plain" "text/plain" "-pear.txt"))
             (message (list :headers-overlay (make-overlay (point-min) (point-min)))))
        (unwind-protect
            (cl-letf (((symbol-function 'notmuch-show-get-message-properties)
                       (lambda () message))
                      ((symbol-function 'notmuch-show-message-extent)
                       (lambda () (cons (point-min) (point-max))))
                      ((symbol-function 'notmuch-show-get-message-id)
                       (lambda (&rest _) "id:sample@example.test"))
                      ((symbol-function 'notmuch--call-process)
                       (lambda (&rest _) (insert mail) 0)))
              (switch-to-buffer (current-buffer))
              (put-text-property (button-start second) (button-end second)
                                 :notmuch-part '(:filename "-pear.txt"))
              (goto-char (button-start first))
              (dolist (name '("report" "pear"))
                (search-forward name)
                (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t))
              (let* ((unread-command-events '(?n ?y ?\r ?\C-g))
                     (out (emacsvox-test--command-output 'notmuch-show-save-attachments)))
                (dolist (name '("report" "pear"))
                  (emacsvox-test--check-live-only out name))
                (should (string-search "1 attachment saved" (car out)))
                (should-not (file-exists-p (expand-file-name "report.pdf" folder)))
                (with-temp-buffer
                  (insert-file-contents (expand-file-name "pear.txt" folder))
                  (should (equal "Two" (string-trim (buffer-string)))))))
          (delete-directory folder t))))))

(ert-deftest emacsvox-notmuch-part-toggle-keeps-the-label-and-confirms-once ()
  "Direct toggles and Return keep marks and mutes after the button is redrawn."
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (let* ((button (emacsvox-notmuch-test--insert-part-row 2 "Contents"))
           (body (button-get button 'overlay))
           (voice-lock-mode t))
      (goto-char (button-start button))
      (search-forward "report")
      (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
      (search-forward "application")
      (put-text-property (match-beginning 0) (point) 'personality 'inaudible)
      (goto-char (button-start button))
      (dolist (command '(notmuch-show-toggle-part-invisibility push-button
                         push-button notmuch-show-toggle-part-invisibility))
        (let* ((hide (not (overlay-get body 'invisible)))
               (out (emacsvox-test--command-output command)))
          (should (eq (overlay-get body 'invisible) hide))
          (should (string-search (if hide "hidden" "shown") (car out)))
          (should (= 1 (length (nth 1 out))))
          (emacsvox-test--check-live-only out "report")
          (should (string-search ".pdf" (nth 2 out)))
          (save-excursion
            (goto-char (button-start button))
            (search-forward "report")
            (should (emacsvox-aural--marked-at-p (1- (point))))
            (search-forward "application")
            (should (eq (get-char-property (1- (point)) 'personality) 'inaudible)))))
      (should (equal (button-label button) "[ report.pdf: application/pdf ]"))
      (should-not (text-properties-at 0 (button-get button :base-label))))))

(ert-deftest emacsvox-notmuch-part-row-enter-toggles-from-whitespace ()
  "Arrow navigation and Enter toggle the part from either side of its control."
  (save-window-excursion
    (with-temp-buffer
      (let* ((button (emacsvox-notmuch-test--insert-part-row 6 "Part content"))
             (body (button-get button 'overlay))
             events)
        (switch-to-buffer (current-buffer))
        (goto-char (point-min))
        (when (display-graphic-p) (redisplay t))
        (let ((line-move-visual nil)) (call-interactively #'next-line))
        (should (= (current-column) 0))
        (should-not (button-at (point)))
        (cl-letf (((symbol-function 'emacsvox-aural-submit)
                   (emacsvox-test--notmuch-submission-recorder
                    (lambda (event) (push event events)))))
          (dolist (location '(leading trailing))
            (when (eq location 'trailing) (end-of-line))
            (let ((column (current-column)))
              (call-interactively (key-binding (kbd "RET")))
              (if (eq location 'trailing)
                  (should (eolp))
                (should (= (current-column) column))))
            (should (eq (not (null (overlay-get body 'invisible)))
                        (eq location 'leading)))))
        (should (equal (nreverse events)
                       '((icon close-object) (speak "attachment report.pdf hidden")
                         (icon open-object) (speak "attachment report.pdf shown"))))))))

(ert-deftest emacsvox-notmuch-part-row-enter-uses-configured-default ()
  "A non-renderable control uses its configured action once from indentation."
  (with-temp-buffer
    (emacsvox-notmuch-test--insert-part-row 2)
    (goto-char (point-min))
    (forward-line)
    (let ((notmuch-show-part-button-default-action 'notmuch-show-save-part)
          (calls 0) events)
      (cl-letf (((symbol-function 'notmuch-show-apply-to-current-part-handle)
                 (lambda (function &optional _type)
                   (should (eq function #'mm-save-part))
                   (should (equal (notmuch-show-get-part-properties)
                                  emacsvox-notmuch-test--attachment))
                   (cl-incf calls)))
                ((symbol-function 'emacsvox-aural-submit)
                 (emacsvox-test--notmuch-submission-recorder
                  (lambda (event) (push event events)))))
        (call-interactively (key-binding (kbd "RET"))))
      (should (= calls 1))
      (should (= (current-column) 0))
      (should (equal (nreverse events)
                     '((icon save-object) (speak "Saved attachment report.pdf")))))))

(ert-deftest emacsvox-notmuch-part-row-explicit-actions-resolve-part ()
  "Save, view, viewer selection, MIME choice and pipe resolve the same row."
  (with-temp-buffer
    (let ((button (emacsvox-notmuch-test--insert-part-row 4)))
      ;; A containing multipart may own the indentation's metadata.
      (goto-char (button-start button))
      (put-text-property (line-beginning-position) (button-start button)
                         :notmuch-part '(:content-type "multipart/mixed")))
    (goto-char (point-min))
    (forward-line)
    (dolist (position (list (point) (+ (point) 2) (line-end-position)))
      (goto-char position)
      (dolist (command '(notmuch-show-save-part notmuch-show-view-part
                         notmuch-show-interactively-view-part
                         notmuch-show-choose-mime-of-part notmuch-show-pipe-part))
        (let ((calls 0) spoken)
          (cl-letf (((symbol-function 'notmuch-show-apply-to-current-part-handle)
                     (lambda (&rest _)
                       (should (equal (notmuch-show-get-part-properties)
                                      emacsvox-notmuch-test--attachment))
                       (cl-incf calls)))
                    ((symbol-function 'completing-read) (lambda (&rest _) "text/plain"))
                    ((symbol-function 'emacsvox-aural-submit)
                     (lambda (text &rest _) (setq spoken text))))
            (call-interactively command))
          (should (= calls 1))
          (unless (eq command 'notmuch-show-pipe-part)
            (should (string-match-p "attachment report.pdf" spoken)))
          (should (= (point) position)))))))

(ert-deftest emacsvox-notmuch-part-row-rejects-hidden-mixed-and-ambiguous-rows ()
  "Whitespace resolution never reaches hidden, mixed, multiple or other rows."
  (dolist (case '(hidden partial-hidden mixed multiple other-row html))
    (with-temp-buffer
      (let ((button (emacsvox-notmuch-test--insert-part-row 3)))
        (goto-char (button-start button))
        (pcase case
          ('hidden (overlay-put (make-overlay (button-start button) (button-end button))
                                'invisible t))
          ('partial-hidden (put-text-property (1+ (point)) (+ (point) 2) 'invisible t))
          ('mixed (beginning-of-line) (insert "Quoted text "))
          ('multiple (end-of-line)
                     (insert-text-button "Second" 'type 'notmuch-show-part-button-type))
          ('html (delete-region (button-start button) (button-end button))
                 (insert-text-button "Link" 'shr-url "https://example.invalid/")))
        (goto-char (point-min))
        (unless (eq case 'other-row) (forward-line))
        (let ((calls 0))
          (cl-letf (((symbol-function 'notmuch-show-toggle-message)
                     (lambda () (interactive) (cl-incf calls))))
            (call-interactively (key-binding (kbd "RET"))))
          (should (= calls 1)))
        (should-error (notmuch-show-get-part-properties))))))

(ert-deftest emacsvox-notmuch-part-row-preserves-direct-targets-and-errors ()
  "Direct controls and links keep their actions; failed row actions retain point."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((button (emacsvox-notmuch-test--insert-part-row 2))
            activated)
        (button-put button 'action (lambda (target) (setq activated target)))
        (goto-char (button-start button))
        (should (eq (key-binding (kbd "RET")) 'push-button))
        ;; `push-button' interprets non-character events as pointer events.
        ;; Supply the real RET event instead of inheriting an earlier arrow key.
        (let ((last-command-event 'right))
          (execute-kbd-macro (kbd "RET")))
        (should (eq activated button))
        (should (equal (notmuch-show-get-part-properties)
                       emacsvox-notmuch-test--attachment))
        (button-put button 'action (lambda (_) (error "Action failed")))
        (beginning-of-line)
        (let ((position (point)))
          (should-error (call-interactively (key-binding (kbd "RET"))))
          (should (= (point) position))))
      (goto-char (point-max))
      (let ((start (point)))
        (insert-text-button "Link" 'shr-url "https://example.invalid/"
                            'action (lambda (_) 'link-action))
        (put-text-property start (point) :notmuch-part '(:content-type "text/html"))
        (goto-char start)
        (should (eq (key-binding (kbd "RET")) 'push-button))
        (should (equal (notmuch-show-get-part-properties) '(:content-type "text/html")))
        (should (eq (button-activate (button-at (point))) 'link-action))))))

(ert-deftest emacsvox-notmuch-show-save-part-confirms-filename ()
  "Saving one part confirms the attachment that was saved."
  (with-temp-buffer
    (insert "attachment")
    (put-text-property
     (point-min) (point-max)
     :notmuch-part emacsvox-notmuch-test--attachment)
    (goto-char (point-min))
    (let ((ems--interactive-fn-name 'notmuch-show-save-part)
          (calls 0)
          events)
      (cl-letf
          (((symbol-function 'emacsvox-aural-submit)
            (emacsvox-test--notmuch-submission-recorder
             (lambda (event) (push event events)))))
        (should
         (eq
          (emacsvox--advice-notmuch-show-save-part-around
           (lambda ()
             (cl-incf calls)
             'saved))
          'saved)))
      (should (= calls 1))
      (should
       (equal
        (nreverse events)
        '((icon save-object)
          (speak "Saved attachment report.pdf")))))))

(ert-deftest emacsvox-notmuch-declined-overwrite-keeps-file-and-speech-quiet ()
  "Declining an overwrite through either save key produces no success cue."
  (with-temp-buffer
    (let ((button (emacsvox-notmuch-test--insert-part-row 2))
          (file (make-temp-file "notmuch-attachment-" nil nil "original"))
          (notmuch-show-part-button-default-action 'notmuch-show-save-part)
          (refusals 0) spoken)
      (unwind-protect
          (cl-letf (((symbol-function 'notmuch-show-current-part-handle)
                     (lambda (&rest _)
                       (mm-make-handle (generate-new-buffer " *test part*")
                                       '("application/pdf") nil nil
                                       '(attachment (filename . "report.pdf")))))
                    ((symbol-function 'read-file-name) (lambda (&rest _) file))
                    ((symbol-function 'yes-or-no-p)
                     (lambda (&rest _) (cl-incf refusals) nil))
                    ((symbol-function 'emacsvox-aural-submit)
                     (lambda (&rest args) (push args spoken)))
                    ((symbol-function 'emacsvox-aural-submit-actions)
                     (lambda (&rest args) (push args spoken))))
            (goto-char (button-start button))
            (save-window-excursion
              (switch-to-buffer (current-buffer))
              (dolist (key '(". s" "RET"))
                (execute-kbd-macro (kbd key))))
            (should (= refusals 2))
            (should-not spoken)
            (should (equal (with-temp-buffer (insert-file-contents file) (buffer-string))
                           "original")))
        (delete-file file)))))

(ert-deftest emacsvox-notmuch-view-part-discards-inline-output ()
  "A viewer fallback into Notmuch's temporary buffer never counts as a view."
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (let* ((button (emacsvox-notmuch-test--insert-part-row 2))
           (notmuch-show-part-button-default-action 'notmuch-show-view-part)
           (mm-enable-external nil)
           (display (symbol-function 'mm-display-part))
           temporary)
      (put-text-property (button-start button) (button-end button) :notmuch-part
                         '(:filename "notes.txt" :computed-type "text/plain"))
      (goto-char (button-start button))
      (cl-letf (((symbol-function 'notmuch-show-current-part-handle)
                 (lambda (&rest _)
                   (let ((content (generate-new-buffer " *Attachment*")))
                     (with-current-buffer content (insert "Contents"))
                     (mm-make-handle content '("text/plain") nil nil
                                     '(attachment (filename . "notes.txt"))))))
                ((symbol-function 'mailcap-mime-info) #'ignore)
                ((symbol-function 'mm-display-external)
                 (lambda (&rest _) (ert-fail "Unexpected external viewer")))
                ((symbol-function 'mm-display-part)
                 (lambda (&rest args)
                   (setq temporary (current-buffer))
                   (prog1 (apply display args)
                     (should (string-search "Contents" (buffer-string)))))))
        (should (eq (key-binding (kbd ". s")) 'notmuch-show-save-part))
        (dolist (command (list (key-binding (kbd ". v")) #'push-button))
          (setq temporary nil)
          (let* ((out (emacsvox-test--command-output command))
                 (wire (car out)))
            (should (bufferp temporary))
            (should-not (buffer-live-p temporary))
            (should (length= (cadr out) 1))
            (should (equal (plist-get (emacsvox-aural-concrete-plan-facts (car (cadr out))) :events)
                           '(operation-failed)))
            (should (length= (split-string wire "No viewer opened") 2))
            (should (string-search "Press dot then s to save" wire))
            (should (string-search "warn-user" wire))
            (should-not (string-match-p "Contents\\|open-object" wire))))))))

(ert-deftest emacsvox-notmuch-view-part-falls-back-to-saving ()
  "Use the actual save result when a viewer is unavailable or disabled."
  (require 'emacsvox-advice)
  (save-window-excursion
    (with-temp-buffer
      (let* ((button (emacsvox-notmuch-test--insert-part-row 2))
             (folder (make-temp-file "notmuch-save" t))
             (file (expand-file-name "saved.pdf" folder))
             (notmuch-show-part-button-default-action 'notmuch-show-view-part)
             (mm-enable-external nil)
             (mm-default-directory folder)
             (emacsvox-speak-messages nil)
             (emacsvox-use-icons t)
             (prompts 0)
             (refusals 0)
             submissions cues)
        (unwind-protect
            (cl-letf (((symbol-function 'notmuch-show-current-part-handle)
                       (lambda (&rest _)
                         (let ((content (generate-new-buffer " *Attachment*")))
                           (with-current-buffer content
                             (insert "Contents"))
                           (mm-make-handle content '("application/pdf") nil nil
                                           '("attachment" (filename . "report.pdf"))))))
                      ((symbol-function 'notmuch-show-get-depth) (lambda () 0))
                      ((symbol-function 'notmuch-mm-display-part-inline) #'ignore)
                      ((symbol-function 'mailcap-mime-info) #'ignore)
                      ((symbol-function 'read-file-name)
                       (lambda (&rest _) (cl-incf prompts) file))
                      ((symbol-function 'yes-or-no-p)
                       (lambda (&rest _) (cl-incf refusals) nil))
                      ((symbol-function 'emacsvox-aural-submit)
                       (lambda (&rest args) (push args submissions)))
                      ((symbol-function 'emacsvox-aural-submit-actions)
                       (lambda (&rest args) (push args cues))))
              (switch-to-buffer (current-buffer))
              (dolist (location '(command beside on-button hidden-beside hidden-button))
                (ert-info ((symbol-name location))
                  (let ((key (if (eq location 'command) ". v" "RET"))
                        (activate
                         (lambda (key)
                           ;; A related MIME part starts hidden.  The first
                           ;; attempt to display it may fall back to saving.
                           (when (memq location '(hidden-beside hidden-button))
                             (button-put button :notmuch-part-hidden t)
                             (button-put button :notmuch-lazy-part
                                         (list nil emacsvox-notmuch-test--attachment
                                               "application/pdf" 2 0 button)))
                           (goto-char (button-start button))
                           (when (memq location '(beside hidden-beside)) (beginning-of-line))
                           (execute-kbd-macro (kbd key)))))
                    (setq submissions nil cues nil)
                    (funcall activate key)
                    (should (equal (with-temp-buffer
                                     (insert-file-contents file) (buffer-string))
                                   "Contents"))
                    (should (= 1 (length submissions)))
                    (pcase-let* ((`(,text . ,args) (car submissions))
                                 (facts (plist-get args :facts)))
                      (should (equal text "Saved attachment report.pdf"))
                      (should (eq 'notmuch (plist-get args :module)))
                      (should (eq 'save (plist-get facts :mail-action-kind)))
                      (should (equal '(operation-completed) (plist-get facts :events)))
                      (should (equal '(save-object)
                                     (mapcar #'emacsvox-aural-compatibility-action-value
                                             (plist-get args :compatibility-actions)))))
                    (should-not cues)
                    (setq submissions nil)
                    (write-region "Keep this" nil file nil 'silent)
                    (funcall activate key)
                    (should-not submissions)
                    (should-not cues)
                    (should (equal (with-temp-buffer
                                     (insert-file-contents file) (buffer-string))
                                   "Keep this"))
                    (delete-file file))))
              (should (= prompts 10))
              (should (= refusals 5)))
          (when (file-exists-p file) (delete-file file))
          (delete-directory folder))))))

(ert-deftest emacsvox-notmuch-show-view-part-confirms-filename ()
  "Viewing one part confirms the attachment that was opened."
  (with-temp-buffer
    (insert "attachment")
    (put-text-property
     (point-min) (point-max)
     :notmuch-part emacsvox-notmuch-test--attachment)
    (goto-char (point-min))
    (let ((ems--interactive-fn-name 'notmuch-show-view-part)
          events)
      (cl-letf
          (((symbol-function 'emacsvox-aural-submit)
            (emacsvox-test--notmuch-submission-recorder
             (lambda (event) (push event events)))))
        (emacsvox--advice-notmuch-show-view-part-around
         (lambda () 'opened)))
      (should
       (equal
        (nreverse events)
        '((icon open-object)
          (speak "Opened attachment report.pdf")))))))

(ert-deftest emacsvox-notmuch-part-button-default-reports-once ()
  "A part button's default save action owns its nested confirmation."
  (with-temp-buffer
    (let ((button
           (insert-text-button
            "[ report.pdf: application/pdf ]"
            'action #'ignore)))
      (put-text-property
       (point-min) (point-max)
       :notmuch-part emacsvox-notmuch-test--attachment)
      (goto-char (point-min))
      (let ((ems--interactive-fn-name
             'notmuch-show-part-button-default)
            (notmuch-show-part-button-default-action
             'notmuch-show-save-part)
            events)
        (cl-letf
            (((symbol-function 'emacsvox-aural-submit)
              (emacsvox-test--notmuch-submission-recorder
               (lambda (event) (push event events)))))
          (emacsvox--advice-notmuch-show-part-button-default-around
           (lambda (&optional _button)
             (emacsvox--advice-notmuch-show-save-part-around
              (lambda () 'saved)))
           button))
        (should
         (equal
          (nreverse events)
          '((icon save-object)
            (speak "Saved attachment report.pdf"))))))))

(ert-deftest emacsvox-notmuch-part-button-announces-visibility ()
  "Return on the button reports the part once, just as it does beside it."
  (save-window-excursion
    (with-temp-buffer
      (let* ((button (emacsvox-notmuch-test--insert-part-row 4 "Part content"))
             (body (button-get button 'overlay))
             (emacsvox-speak-messages nil)
             (emacsvox-use-icons t)
             events)
        (switch-to-buffer (current-buffer))
        (goto-char (+ 3 (button-start button)))
        (should (eq (key-binding (kbd "RET")) 'push-button))
        (cl-letf (((symbol-function 'emacsvox-aural-submit)
                   (lambda (&rest args) (push args events)))
                  ((symbol-function 'emacsvox-aural-submit-actions)
                   (lambda (&rest args) (push args events))))
          (pcase-dolist (`(,hidden ,text ,cue ,action ,state)
                         '((t "attachment report.pdf hidden" close-object hide folded)
                           (nil "attachment report.pdf shown" open-object show expanded)))
            (execute-kbd-macro (kbd "RET"))
            (should (eq hidden (not (null (invisible-p (overlay-start body))))))
            (should (= 1 (length events)))
            (pcase-let* ((`(,spoken . ,args) (pop events))
                         (facts (plist-get args :facts)))
              (should (equal spoken text))
              (should (eq 'notmuch (plist-get args :module)))
              (should (eq 'attachment (plist-get facts :message-part-kind)))
              (should (eq action (plist-get facts :mail-action-kind)))
              (should (eq state (plist-get facts :visibility)))
              (should (equal '(visibility-changed) (plist-get facts :events)))
              (should (equal (list cue)
                             (mapcar #'emacsvox-aural-compatibility-action-value
                                     (plist-get args :compatibility-actions)))))))))))

(ert-deftest emacsvox-notmuch-part-action-has-semantic-context ()
  "A MIME-part action submits its cue, text, and structured intent once."
  (let ((part '(:filename "report.pdf" :content-type "application/pdf"))
        captured)
    (cl-letf
        (((symbol-function 'emacsvox-aural-submit)
          (lambda (content &rest arguments)
            (setq captured (cons content arguments))
            'submission)))
      (should
       (eq
        (emacsvox-notmuch--part-action-feedback 'save part)
        'submission)))
    (pcase-let* ((`(,content . ,arguments) captured)
                 (actions
                  (plist-get arguments :compatibility-actions)))
      (should (equal content "Saved attachment report.pdf"))
      (should
       (equal
        (plist-get arguments :facts)
        '(:role message-part :message-part-kind attachment
          :mail-action-kind save :events (operation-completed)
          :mail-attachments-saved 1)))
      (should (eq (plist-get arguments :module) 'notmuch))
      (should (eq (plist-get arguments :occasion) 'state-change))
      (should (= (length actions) 1))
      (should
       (eq
        (emacsvox-aural-compatibility-action-value (car actions))
        'save-object)))))

(ert-deftest emacsvox-notmuch-native-part-navigation-presents-once ()
  "Attachment navigation preserves voice and one ordered transaction."
  (dolist (icons-enabled '(t nil))
    (with-temp-buffer
      (insert-text-button
       "[ report.pdf: application/pdf ]" 'type 'notmuch-show-part-button-type)
      (put-text-property
       (point-min) (point-max)
       :notmuch-part emacsvox-notmuch-test--attachment)
      (goto-char (point-min))
      (let ((emacsvox-aural-active-scheme 'default)
            (emacsvox-aural-enabled-feature-fragments nil)
            (emacsvox-aural-user-rules nil)
            (emacsvox-aural-session-rules nil)
            (emacsvox-aural-buffer-rules nil)
            (emacsvox-aural-presentation-history nil)
            (emacsvox-aural-presentation-history-limit 20)
            (emacsvox-aural--presentation-sequence 0)
            (emacsvox-aural--submission-sequence 0)
            (emacsvox-aural-plan-presented-hook nil)
            (emacsvox-use-icons icons-enabled)
            (emacsvox-aural-face-presentation-enabled t)
            (voice-lock-mode t)
            events
            submission)
        (cl-letf
            (((symbol-function 'tts-speak)
              (lambda (prepared)
                (with-temp-buffer
                  (insert prepared)
                  (tts-audio-format (point-min) (point-max)))))
             ((symbol-function 'emacsvox-queue-resource)
              (lambda (_resource) (push 'cue events)))
             ((symbol-function 'tts-voice-reset-code)
              (lambda () "RESET"))
             ((symbol-function 'tts--protocol-queue-code) #'ignore)
             ((symbol-function 'tts--protocol-queue-text)
              (lambda (text) (push (list 'text text) events)))
             ((symbol-function 'tts--protocol-silence) #'ignore))
          (setq submission (emacsvox-notmuch--speak-show-button)))
        (should (emacsvox-aural-submission-p submission))
        (should
         (equal
          (nreverse events)
          (if icons-enabled
              '(cue
                (text
                 "Attachment report.pdf, application/pdf, 58 KiB"))
            '((text
               "Attachment report.pdf, application/pdf, 58 KiB")))))
        (should (= (length emacsvox-aural-presentation-history) 1))
        (should
         (= (emacsvox-aural-presentation-record-transaction-id
             (emacsvox-aural-last-presentation))
            1))
        (let* ((plans (emacsvox-aural-submission-plans submission))
               (plan (car plans))
               (facts (emacsvox-aural-concrete-plan-facts plan))
               (content (emacsvox-aural-concrete-plan-content plan))
               (context (emacsvox-aural-concrete-plan-context plan)))
          (should (= (length plans) 1))
          (should (eq (plist-get facts :role) 'message-part))
          (should
           (eq (plist-get facts :message-part-kind) 'attachment))
          (should (eq (plist-get facts :mail-action-kind) 'select))
          (should (equal (plist-get facts :events) '(focus-entered)))
          (should
           (equal
            (mapcar
             #'emacsvox-aural-concrete-action-cue
             (emacsvox-aural-concrete-plan-before plan))
            (and icons-enabled '(item))))
          ;; The face uses voice-annotate; concrete plans retain its
          ;; canonical palette name after alias resolution.
          (should
           (eq
            (emacsvox-aural-concrete-content-voice-request content)
            'annotate))
          (should (eq (plist-get context :module) 'notmuch))
          (should (eq (plist-get context :occasion) 'navigation))
          (should
           (eq
            (plist-get context :icons-enabled)
            icons-enabled)))))))

(ert-deftest emacsvox-notmuch-show-save-attachments-reports-files-written ()
  "Exercise w, including declined queries and overwrites, with real MIME data."
  (require 'emacsvox-advice)
  (save-window-excursion
    (with-temp-buffer
      (setq major-mode 'notmuch-show-mode)
      (use-local-map notmuch-show-mode-map)
      (switch-to-buffer (current-buffer))
      (let* ((folder (make-temp-file "notmuch-save" t))
             (file (expand-file-name "selected.txt" folder))
             (mm-default-directory folder)
             (emacsvox-speak-messages nil)
             (emacsvox-notmuch-mime-depth-limit 1)
             (message (list :body (emacsvox-notmuch-test--nested-mime-body 20)))
             (emacsvox-use-icons t)
             (mail (concat "MIME-Version: 1.0\nContent-Type: multipart/mixed; boundary=sample\n\n"
                           "--sample\nContent-Type: text/plain\n"
                           "Content-Disposition: attachment; filename=first.txt\n\nOne\n"
                           "--sample\nContent-Type: text/plain\n"
                           "Content-Disposition: attachment; filename=second.txt\n\nTwo\n"
                           "--sample--\n"))
             (prompts 0) (declines 0)
             choices submissions)
        (unwind-protect
            (cl-letf (((symbol-function 'notmuch-show-get-message-properties)
                       (lambda () message))
                      ((symbol-function 'notmuch-show-get-message-id)
                       (lambda (&rest _) "id:sample@example.test"))
                      ((symbol-function 'notmuch--call-process)
                       (lambda (&rest _) (insert mail) 0))
                      ((symbol-function 'y-or-n-p)
                       (lambda (&rest _)
                         (pcase (pop choices)
                           ('quit (signal 'quit nil))
                           ('refused (user-error "Stopped"))
                           ('failure (signal 'file-error '("Cannot write" "second.txt")))
                           (answer answer))))
                      ((symbol-function 'yes-or-no-p)
                       (lambda (&rest _) (cl-incf declines) nil))
                      ((symbol-function 'read-file-name)
                       (lambda (&rest _) (cl-incf prompts) file))
                      ((symbol-function 'emacsvox-aural-submit)
                       (lambda (&rest args) (push args submissions))))
              (setq choices '(nil nil))
              (execute-kbd-macro "w")
              (should-not choices)
              (should-not (file-exists-p file))
              (should (= 1 (length submissions)))
              (pcase-let* ((`(,text . ,args) (pop submissions))
                           (facts (plist-get args :facts)))
                (should (equal text "No attachments saved"))
                (should (= (plist-get facts :mail-attachments-saved) 0))
                (should (memq 'has-attachments (plist-get facts :states)))
                (should-not (memq 'operation-completed (plist-get facts :events)))
                (should-not (plist-get args :compatibility-actions)))
              (setq choices '(nil t))
              (execute-kbd-macro "w")
              (should-not choices)
              (should (= prompts 1))
              (should (equal (with-temp-buffer
                               (insert-file-contents file) (string-trim (buffer-string)))
                             "Two"))
              (should (= (length submissions) 1))
              (pcase-let* ((`(,text . ,args) (pop submissions))
                           (facts (plist-get args :facts)))
                (should (equal text "1 attachment saved"))
                (should (= (plist-get facts :mail-attachments-saved) 1))
                (should (eq (plist-get args :module) 'notmuch))
                (should (eq (plist-get facts :mail-action-kind) 'save))
                (should (equal (plist-get facts :events) '(operation-completed)))
                (should (memq 'has-attachments (plist-get facts :states)))
                (should (equal (mapcar #'emacsvox-aural-compatibility-action-value
                                       (plist-get args :compatibility-actions))
                               '(save-object))))
              (setq choices '(t nil))
              (execute-kbd-macro "w")
              (should (= prompts 2))
              (should (= declines 1))
              (should (= 1 (length submissions)))
              (let ((result (pop submissions)))
                (should (equal (car result) "No attachments saved"))
                (should-not (plist-get (cdr result) :compatibility-actions)))
              (should (equal (with-temp-buffer
                               (insert-file-contents file) (string-trim (buffer-string)))
                             "Two"))
              (pcase-dolist (`(,answer ,type)
                             '((quit quit) (refused user-error) (failure file-error)))
                (delete-file file)
                (setq choices (list t answer))
                (let ((err (condition-case data
                               (call-interactively (key-binding "w"))
                             ((quit error) data))))
                  (should (eq (car-safe err) type))
                  (should (string-search "1 attachment saved"
                                         (emacsvox--command-error-text err)))
                  (when (eq type 'file-error)
                    (should (member "second.txt" (cdr err))))
                  (should (equal (with-temp-buffer
                                   (insert-file-contents file) (string-trim (buffer-string)))
                                 "One"))
                  (should-not submissions)))
              (setq mail "Content-Type: text/plain\n\nPlain message.\n")
              (execute-kbd-macro "w")
              (should (= (length submissions) 1))
              (pcase-let* ((`(,text . ,args) (pop submissions))
                           (facts (plist-get args :facts)))
                (should (equal text "No attachments to save"))
                (should-not (memq 'operation-completed (plist-get facts :events)))
                (should-not (memq 'has-attachments (plist-get facts :states)))))
          (when (file-exists-p file) (delete-file file))
          (delete-directory folder))))))

(defun emacsvox-notmuch-test--insert-quote-mail (id parts)
  "Render an open synthetic message with ID and MIME PARTS."
  (let ((inhibit-read-only t)
        (notmuch-show-indent-content t)
        (mm-text-html-renderer 'shr))
    (goto-char (point-max))
    (notmuch-show-insert-msg
     (list :id id :match t :tags '("unread") :date_relative "today"
           :headers (list :From "reader@example.invalid" :Subject id)
           :body parts)
     1)))

(defun emacsvox-notmuch-test--find-text (text)
  "Move to the start of TEXT in the test buffer and return point."
  (goto-char (point-min))
  (search-forward text)
  (goto-char (match-beginning 0)))

(ert-deftest emacsvox-notmuch-show-summary-follows-the-message-at-point ()
  "Keep marks and mutes on the matching headers, even with point in the body."
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (notmuch-show-mode)
    (let* ((inhibit-read-only t)
           (voice-lock-mode t)
           (notmuch-message-headers '("Subject" "To" "Cc" "Date"))
           (notmuch-show-relative-dates t)
           (notmuch-show-indent-content t)
           (emacsvox-notmuch-show-message-fields '(from date subject to cc tags))
           (headers '(:From "Clare Olive <sender@example.invalid>"
                      :Subject "Orchard Pears"
                      :To "Dana Apple <reader@example.invalid>"
                      :Cc "Leslie Plum <other@example.invalid>"
                      :Date "8 December 2026"))
           (message (list :id "one" :match t :tags '("inbox" "garden")
                          :date_relative "Tuesday" :headers headers
                          :body '((:id 1 :content-type "text/plain" :content "Pears today")))))
      (notmuch-show-insert-msg message 1)
      (dolist (word '("Olive" "Pears" "Apple" "garden"))
        (let ((beg (emacsvox-notmuch-test--find-text word)))
          (overlay-put (make-overlay beg (+ beg (length word))) 'secret t)))
      (let ((date (emacsvox-notmuch-test--find-text "Tuesday"))
            (name (emacsvox-notmuch-test--find-text "Plum")))
        (put-text-property date (+ date 7) 'personality 'inaudible)
        (put-text-property name (+ name 4) 'emacsvox-aural--password-source 'concealed-text))
      (emacsvox-notmuch-test--find-text "Pears today")
      (let ((position (point)))
        (set-buffer-modified-p nil)
        (let ((out (emacsvox-test--command-output 'emacsvox-notmuch-speak-show-message)))
          (dolist (word '("Olive" "Pears" "Apple" "garden"))
            (emacsvox-test--check-live-only out word))
          (should-not (string-search "Tuesday" (car out)))
          (should-not (string-search "Plum" (prin1-to-string out)))
          (should (string-search "Orchard" (nth 2 out))))
        (should (= (point) position))
        (should-not (buffer-modified-p))
        (save-restriction
          (narrow-to-region position (point-max))
          (let ((text (emacsvox-notmuch-format-show-message message)))
            (should (get-text-property (string-search "Olive" text)
                                       'emacsvox-aural--password-source text))
            (should (= (point-min) position)))))
      (let* ((other (list :id "two" :headers headers))
             (text (emacsvox-notmuch-format-show-message other)))
        (should-not (text-property-not-all 0 (length text)
                                          'emacsvox-aural--password-source nil text))
        (should-not (text-properties-at 0 (plist-get headers :From)))))))

(ert-deftest emacsvox-notmuch-opening-a-thread-keeps-only-matching-search-marks ()
  "Carry a marked subject and the matching sender to Show and its source label."
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (notmuch-search-mode)
    (let ((inhibit-read-only t)
          (row (copy-tree emacsvox-notmuch-test--search-result))
          (search (current-buffer)))
      (setf (plist-get row :thread) "31"
            (plist-get row :subject) "Orchard Pears"
            (plist-get row :tags) '("garden" "inbox")
            (plist-get row :authors) "Amy Apple, Clare Olive, Dan Lime")
      (emacsvox-notmuch-test--insert-rendered-search-result row)
      (dolist (word '("Olive" "Pears" "garden"))
        (let ((beg (emacsvox-notmuch-test--find-text word)))
          (overlay-put (make-overlay beg (+ beg (length word))) 'secret t)))
      (let ((beg (emacsvox-notmuch-test--find-text "Lime")))
        (put-text-property beg (+ beg 4) 'personality 'inaudible))
      (let ((beg (emacsvox-notmuch-test--find-text "Apple")))
        (put-text-property beg (+ beg 5) 'emacsvox-aural--password-source 'concealed-text))
      (dolist (id '("thread:31" "thread:32"))
        (with-temp-buffer
          (rename-buffer "*Orchard Pears*" t)
          (notmuch-show-mode)
          (setq notmuch-show-parent-buffer search notmuch-show-thread-id id)
          (let ((voice-lock-mode t)
                (emacsvox-notmuch-show-message-fields '(from subject tags))
                (notmuch-message-headers '("Subject")))
            (dolist (sender '("Clare Olive" "Dan Lime" "Amy Apple"))
              (goto-char (point-max))
              (notmuch-show-insert-msg
               (list :id sender :match t :tags '("inbox" "garden") :date_relative "today"
                     :headers (list :From (concat sender " <test@example.invalid>")
                                    :Subject (if (equal sender "Amy Apple")
                                                 "Other Orchard Pears" "Re: Orchard Pears"))
                     :body '((:id 1 :content-type "text/plain" :content "Olive and Pears")))
               1))
            (goto-char (point-min))
            (set-buffer-modified-p nil)
            (run-hooks 'notmuch-show-hook)
            (should (bobp))
            (should-not (buffer-modified-p))
            (let ((out (emacsvox-test--command-output 'emacsvox-notmuch-speak-show-message)))
              (dolist (word '("Olive" "Pears" "garden"))
                (if (equal id "thread:31")
                    (emacsvox-test--check-live-only out word)
                  (should (string-search word (nth 2 out))))))
            (emacsvox-notmuch-test--find-text "Dan Lime")
            (let ((out (emacsvox-test--command-output 'emacsvox-notmuch-speak-show-message)))
              (should (eq (not (string-search "Lime" (car out))) (equal id "thread:31"))))
            (should-not (emacsvox-aural--marked-at-p
                         (emacsvox-notmuch-test--find-text "Olive and Pears")))
            (emacsvox-notmuch-test--find-text "Other Orchard Pears")
            (should-not (emacsvox-aural--marked-at-p (+ (point) 14)))
            (let ((out (emacsvox-test--command-output 'emacsvox-notmuch-speak-show-message)))
              (should (eq (not (string-search "Apple" (car out))) (equal id "thread:31"))))))))))

(ert-deftest emacsvox-notmuch-show-title-reflects-a-new-mark-on-a-long-subject ()
  "Keep a direct mark on a truncated subject out of the source label."
  (require 'emacsvox-test-speech)
  (let* ((subject (concat "Orchard Pears " (make-string 32 ?x)))
         (title (format "*%s*<2>" (truncate-string-to-width subject 30 nil nil t))))
    (with-temp-buffer
      (rename-buffer title)
      (notmuch-show-mode)
      (emacsvox-notmuch-test--insert-quote-mail
       subject '((:id 1 :content-type "text/plain" :content "Pears today")))
      (let ((beg (emacsvox-notmuch-test--find-text "Pears")))
        (overlay-put (make-overlay beg (+ beg 5)) 'secret t))
      (emacsvox-notmuch-test--find-text "Pears today")
      (let ((name (emacsvox-aural--feedback-buffer-name)))
        (should (equal (buffer-name) title))
        (should (string-search "Orchard" name))
        (should-not (string-search "Pears" name))))))

(ert-deftest emacsvox-notmuch-tag-redraw-keeps-search-fields-on-their-thread ()
  "Retain marks when another row changes length without marking its neighbour."
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (notmuch-search-mode)
    (let ((inhibit-read-only t)
          (emacsvox-notmuch-search-result-fields '(subject authors tags))
          (voice-lock-mode t))
      (dolist (id '("one" "two"))
        (let ((row (copy-tree emacsvox-notmuch-test--search-result)))
          (setf (plist-get row :thread) id
                (plist-get row :subject) "Orchard Pears"
                (plist-get row :authors) "Clare Olive"
                (plist-get row :tags) '("garden" "inbox"))
          (emacsvox-notmuch-test--insert-rendered-search-result row)))
      (dolist (word '("Pears" "garden"))
        (let ((start (emacsvox-notmuch-test--find-text word)))
          (overlay-put (make-overlay start (+ start (length word))) 'secret t)))
      (let ((start (emacsvox-notmuch-test--find-text "Olive")))
        (put-text-property start (+ start 5) 'personality 'inaudible))
      (forward-line 1)
      (notmuch-search-set-tags '("archive" "garden" "inbox") (point-min))
      (should (equal (plist-get (notmuch-search-get-result) :thread) "two"))
      (let ((out (emacsvox-test--command-output 'emacsvox-notmuch-speak-search-result)))
        (should (string-search "Pears" (nth 2 out)))
        (should (string-search "Olive" (car out))))
      (goto-char (point-min))
      (let ((out (emacsvox-test--command-output 'emacsvox-notmuch-speak-search-result)))
        (dolist (word '("Pears" "garden"))
          (emacsvox-test--check-live-only out word))
        (should (string-search "archive" (nth 2 out)))
        (should-not (string-search "Olive" (car out)))))))

(ert-deftest emacsvox-notmuch-tag-redraw-keeps-show-sender-date-and-tags ()
  "Keep the sender and date protected when Show replaces its summary."
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (notmuch-show-mode)
    (let ((inhibit-read-only t)
          (notmuch-show-relative-dates t)
          (emacsvox-notmuch-show-message-fields '(from date tags)))
      (notmuch-show-insert-msg
       (list :id "one" :match t :tags '("garden" "inbox") :date_relative "Tuesday"
             :headers '(:From "Clare Olive <sender@example.invalid>" :Subject "Topic")
             :body '((:id 1 :content-type "text/plain" :content "Meeting")))
       1)
      (dolist (word '("Olive" "garden"))
        (let ((start (emacsvox-notmuch-test--find-text word)))
          (overlay-put (make-overlay start (+ start (length word))) 'secret t)))
      (let ((start (emacsvox-notmuch-test--find-text "Tuesday")))
        (put-text-property start (+ start 7) 'emacsvox-aural--password-source 'concealed-text))
      (let* ((start (emacsvox-notmuch-test--find-text "Topic"))
             (overlay (make-overlay start (+ start 5))))
        (overlay-put overlay 'secret t)
        (emacsvox-notmuch-test--find-text "Meeting")
        (notmuch-show-set-tags '("archive" "garden" "inbox"))
        (should (looking-at "Meeting"))
        (delete-overlay overlay)
        (should-not (emacsvox-aural--marked-at-p (emacsvox-notmuch-test--find-text "Topic"))))
      (let ((out (emacsvox-test--command-output 'emacsvox-notmuch-speak-show-message)))
        (dolist (word '("Olive" "garden"))
          (emacsvox-test--check-live-only out word))
        (should (string-search "archive" (nth 2 out)))
        (should-not (string-search "Tuesday" (prin1-to-string out)))))))

(ert-deftest emacsvox-notmuch-refresh-marks-follow-reordered-search-threads ()
  "Keep the same field on its thread when the refreshed search arrives in parts."
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (notmuch-search-mode)
    (let ((inhibit-read-only t)
          (voice-lock-mode t)
          (emacsvox-notmuch-search-result-fields '(authors subject tags)))
      (cl-labels
          ((append-row (id &optional changed)
             (let ((row (copy-tree emacsvox-notmuch-test--search-result)))
               (setf (plist-get row :thread) id
                     (plist-get row :authors) "Clare Olive"
                     (plist-get row :subject) (if changed "Recent Apricots" "Orchard Pears")
                     (plist-get row :tags) (if changed '("archive" "garden") '("garden")))
               (notmuch-search-append-result row))))
        (dolist (id '("one" "two" "three")) (append-row id))
        (let ((start (emacsvox-notmuch-test--find-text "Pears")))
          (overlay-put (make-overlay start (+ start 5)) 'secret t))
        (forward-line 1)
        (dolist (word '("Olive" "Pears" "garden"))
          (search-forward word)
          (let ((start (match-beginning 0)))
            (if (equal word "Olive")
                (put-text-property start (point) 'personality 'inaudible)
              (put-text-property start (point) 'secret t))))
        ;; Notmuch re-enters the mode before clearing and refilling the buffer.
        (notmuch-search-mode)
        (erase-buffer)
        (append-row "three")
        (goto-char (point-min))
        (let ((out (emacsvox-test--command-output 'emacsvox-notmuch-speak-search-result)))
          (should (string-search "Pears" (nth 2 out)))
          (should (string-search "Olive" (car out))))
        (append-row "two" t)
        (forward-line 1)
        (let ((out (emacsvox-test--command-output 'emacsvox-notmuch-speak-search-result)))
          (should-not (string-search "Olive" (car out)))
          (should (string-search "Apricots" (nth 2 out)))
          (emacsvox-test--check-live-only out "garden"))
        (append-row "one")
        (forward-line 1)
        (let ((out (emacsvox-test--command-output 'emacsvox-notmuch-speak-search-result)))
          (should (string-search "Olive" (car out)))
          (emacsvox-test--check-live-only out "Pears"))))))

(ert-deftest emacsvox-notmuch-refresh-marks-expire-with-their-search ()
  "Forget unmatched fields on exit or failure, even for a silent search."
  (dolist (status '(exit signal))
    (with-temp-buffer
      (notmuch-search-mode)
      (let* ((inhibit-read-only t)
             (row (copy-tree emacsvox-notmuch-test--search-result))
             (buffer (current-buffer))
             properties)
        (setf (plist-get row :thread) "one" (plist-get row :subject) "Orchard Pears")
        (notmuch-search-append-result row)
        (let ((start (emacsvox-notmuch-test--find-text "Pears")))
          (put-text-property start (+ start 5) 'secret t))
        (notmuch-search-mode)
        (erase-buffer)
        (emacsvox-notmuch-test--with-fake-search-process
            ('current buffer properties status 0)
          (should emacsvox-notmuch--pending-search-marks)
          (emacsvox--advice-notmuch-search-process-sentinel-after 'old "")
          (should emacsvox-notmuch--pending-search-marks)
          (emacsvox--advice-notmuch-search-process-sentinel-after 'current "")
          (should-not emacsvox-notmuch--pending-search-marks))
        (notmuch-search-append-result row)
        (should-not (emacsvox-aural--marked-at-p
                     (emacsvox-notmuch-test--find-text "Pears")))))))

(ert-deftest emacsvox-notmuch-refresh-marks-stay-with-the-message-and-body-line ()
  "Restore marks only on the same message and body line after a refresh."
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (notmuch-show-mode)
      (let ((inhibit-read-only t)
            (notmuch-show-thread-id "thread:one")
            (notmuch-show-mark-read-tags nil)
            (notmuch-message-headers '("Subject" "To"))
            (emacsvox-notmuch-show-message-fields '(from subject tags))
            (voice-lock-mode t)
            (order '("one" "two")))
        (cl-letf (((symbol-function 'notmuch--run-show)
                   (lambda (&rest _)
                     (list
                      (mapcar
                       (lambda (id)
                         (list
                          (list :id id :match t :tags '("inbox") :date_relative "today"
                                :headers '(:Subject "Orchard Pears" :From "Clare Olive")
                                :body '((:id 1 :content-type "text/plain"
                                         :content "Here is Mango today.\nHere is Mango today.\nApple Lime.")))))
                       order)))))
          (notmuch-show--build-buffer)
          (dolist (word '("Olive" "Pears" "Mango"))
            (let ((start (emacsvox-notmuch-test--find-text word)))
              (overlay-put (make-overlay start (+ start (length word))) 'secret t)))
          (let ((fruit (emacsvox-notmuch-test--find-text "Apple"))
                (mute (emacsvox-notmuch-test--find-text "Lime")))
            (put-text-property fruit (+ fruit 5) 'emacsvox-aural--password-source 'concealed-text)
            (put-text-property mute (+ mute 4) 'personality 'inaudible))
          (setq order '("two" "one"))
          (notmuch-show-refresh-view t)
          (goto-char (point-min))
          (should (equal (notmuch-show-get-message-id t) "two"))
          (dolist (word '("Olive" "Pears" "Mango" "Apple" "Lime"))
            (should-not (emacsvox-aural--marked-at-p (emacsvox-notmuch-test--find-text word))))
          (notmuch-show-goto-message-next)
          (should (equal (notmuch-show-get-message-id t) "one"))
          (let ((out (emacsvox-test--command-output 'emacsvox-notmuch-speak-show-message)))
            (dolist (word '("Pears" "Olive")) (emacsvox-test--check-live-only out word)))
          (search-forward "Mango")
          (emacsvox-test--check-live-only
           (emacsvox-test--command-output 'move-beginning-of-line) "Mango")
          (forward-line 1)
          (search-forward "Mango")
          (should-not (emacsvox-aural--marked-at-p (match-beginning 0)))
          (search-forward "Apple")
          (let ((out (emacsvox-test--command-output 'move-beginning-of-line)))
            (should-not (string-search "Apple" (prin1-to-string out)))
            (should-not (string-search "Lime" (car out)))))))))

(ert-deftest emacsvox-notmuch-refresh-marks-ignore-a-change-of-indentation ()
  "Keep a direct sender mark when a message moves to a different depth."
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (notmuch-show-mode)
      (let ((inhibit-read-only t)
            (notmuch-show-thread-id "thread:one")
            (notmuch-show-mark-read-tags nil)
            (notmuch-show-indent-content t)
            (msg '(:id "one" :match t :tags ("inbox") :date_relative "today"
                   :headers (:From "Clare Olive" :Subject "Topic")
                   :body ((:id 1 :content-type "text/plain" :content "Body Mango")))))
        (notmuch-show-insert-msg (copy-tree msg) 1)
        (dolist (word '("Olive" "Mango"))
          (let ((start (emacsvox-notmuch-test--find-text word)))
            (overlay-put (make-overlay start (+ start 5)) 'secret t)))
        (cl-letf (((symbol-function 'notmuch--run-show)
                   (lambda (&rest _) (list (list (list (copy-tree msg)))))))
          (notmuch-show-refresh-view t))
        (emacsvox-test--check-live-only
         (emacsvox-test--command-output 'emacsvox-notmuch-speak-show-message) "Olive")
        (should (emacsvox-aural--marked-at-p
                 (emacsvox-notmuch-test--find-text "Mango")))))))

(defun emacsvox-notmuch-test--reply (search position mark check)
  "Reply from a Notmuch view with the reply at POSITION.
SEARCH selects Search, Tree, the flat list or nil for Show.  Call MARK in
the original view and CHECK with the opening feedback in the draft."
  (require 'emacsvox-test-speech)
  (require 'notmuch-mua)
  (require 'emacsvox-message)
  (ert-with-temp-directory directory
    (let* ((message-directory directory)
           (message-auto-save-directory nil)
           (message-signature (and (eq position 'above) "Signature Mango"))
           (message-citation-line-function #'message-insert-citation-line)
           (message-cite-style nil)
           (message-cite-reply-position position)
           (message-setup-hook nil)
           (notmuch-mua-user-agent-function nil)
           (notmuch-mua-cite-function #'message-cite-original)
           (notmuch-message-replied-tags nil)
           (notmuch-show-process-crypto nil)
           (notmuch-message-headers '("Subject" "To" "Date"))
           (user-mail-address "reader@example.invalid")
           (user-full-name "Test Reader")
           (sender "Clare Olive <sender@example.invalid>")
           (other "Julia Apricot <julia@example.invalid>")
           (date "Tue, 8 Dec 2026 12:00:00 +1100")
           (source (list :id "one" :match t :tags '("inbox") :date_relative "today"
                         :headers (list :From sender :Subject "Orchard Pears" :Date date
                                        :To (concat "Reader <reader@example.invalid>, " other))
                         :body '((:id 1 :content-type "text/plain"
                                 :content "Unmarked text.\nHere is Mango.\nHere is Mango.\nPlum Lime.\n> Peach.")))))
      (save-window-excursion
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (let ((draft (generate-new-buffer " *reply*"))
                (inhibit-read-only t))
            (unwind-protect
                (progn
                  (cond
                   ((memq search '(tree flat))
                    (require 'notmuch-tree)
                    (notmuch-tree-mode)
                    (setq-local notmuch-tree-unthreaded (eq search 'flat))
                    (let ((notmuch-tree-target-msg "found"))
                      (notmuch-tree-insert-forest (list (list (list (copy-tree source)))))))
                   (search
                    (let ((row (copy-tree emacsvox-notmuch-test--search-result)))
                      (notmuch-search-mode)
                      (setf (plist-get row :thread) "example"
                            (plist-get row :subject) "Orchard Pears"
                            (plist-get row :authors) "Clare Olive")
                      (emacsvox-notmuch-test--insert-rendered-search-result row)))
                   (t
                    (notmuch-show-mode)
                    (notmuch-show-insert-msg (copy-tree source) 1)))
                  (funcall mark)
                  (cl-letf (((symbol-function 'notmuch-call-notmuch-sexp)
                             (lambda (&rest _)
                               (list :reply-headers
                                     (list :From "Test Reader <reader@example.invalid>"
                                           :To sender :Cc other :Subject "Re: Orchard Pears")
                                     :original (copy-tree source))))
                            ((symbol-function 'notmuch-mua-pop-to-buffer)
                             (lambda (name _)
                               (switch-to-buffer draft)
                               (rename-buffer name t)
                               (notmuch-message-mode)))
                            ((symbol-function 'notmuch-address-setup) #'ignore)
                            ((symbol-function 'notmuch-fcc-header-setup) #'ignore)
                            ((symbol-function 'notmuch-mua-maybe-set-window-dedicated) #'ignore))
                    (let ((out (emacsvox-test--command-output
                                (cond ((memq search '(tree flat)) 'notmuch-tree-reply)
                                      (search 'notmuch-search-reply-to-thread)
                                      (t 'notmuch-show-reply)))))
                      (should (eq (current-buffer) draft))
                      (should-not (buffer-modified-p))
                      (funcall check out))))
              (when (buffer-live-p draft)
                (with-current-buffer draft
                  (setq-local message-kill-buffer-query nil)
                  (set-buffer-modified-p nil)
                  (kill-buffer draft))))))))))

(ert-deftest emacsvox-notmuch-reply-keeps-displayed-header-marks ()
  "Keep marks on the matching draft headers, attribution and recipient label."
  (dolist (search '(nil t tree flat))
    (let ((words (if search '("Olive" "Pears") '("Olive" "Pears" "Apricot"))))
      (emacsvox-notmuch-test--reply
       search 'below
       (lambda ()
         (dolist (word words)
           (let ((beg (emacsvox-notmuch-test--find-text word)))
             (overlay-put (make-overlay beg (+ beg (length word))) 'secret t))))
       (lambda (out)
         (should (looking-at "Clare Olive .* writes:"))
         (emacsvox-test--check-live-only out "Olive")
         (dolist (word words)
           (emacsvox-notmuch-test--find-text word)
           (emacsvox-test--check-live-only
            (emacsvox-test--command-output 'move-beginning-of-line) word))
         (should (string-search "Re: Orchard Pears" (buffer-string)))
         (should (string-search "Clare Olive <sender@example.invalid>" (buffer-string)))
         (should (string-search "> Unmarked text." (buffer-string))))))))

(ert-deftest emacsvox-notmuch-reply-keeps-marked-quotation-lines ()
  "Keep the second copy marked through citation, leaving a signature alone."
  (dolist (position '(above below))
    (emacsvox-notmuch-test--reply
     nil position
     (lambda ()
       (goto-char (point-min))
       (search-forward "Mango" nil nil 2)
       (overlay-put (make-overlay (- (point) 5) (point)) 'secret t)
       (search-forward "Plum")
       (put-text-property (- (point) 4) (point) 'emacsvox-aural--password-source 'concealed-text)
       (search-forward "Lime")
       (put-text-property (- (point) 4) (point) 'personality 'inaudible)
       (search-forward "Peach")
       (put-text-property (- (point) 5) (point) 'secret t))
     (lambda (_out)
       (setq-local voice-lock-mode t)
       (when (eq position 'above)
         (emacsvox-notmuch-test--find-text "Signature Mango")
         (should-not (emacsvox-aural--marked-at-p (+ (point) 10))))
       (emacsvox-notmuch-test--find-text "> Here is Mango.")
       (should-not (emacsvox-aural--marked-at-p (+ (point) 10)))
       (forward-line 1)
       (should (looking-at "> Here is Mango"))
       (end-of-line)
       (emacsvox-test--check-live-only
        (emacsvox-test--command-output 'move-beginning-of-line) "Mango")
       (search-forward "Plum Lime")
       (let ((out (emacsvox-test--command-output 'move-beginning-of-line)))
         (should-not (string-search "Plum" (prin1-to-string out)))
         (should-not (string-search "Lime" (car out))))
       (search-forward ">> Peach")
       (emacsvox-test--check-live-only
        (emacsvox-test--command-output 'move-beginning-of-line) "Peach")))))

(ert-deftest emacsvox-notmuch-headers-with-only-a-subject ()
  "When the one header stays visible, neither toggle claims to hide it."
  (with-temp-buffer
    (notmuch-show-mode)
    (let ((notmuch-message-headers '("Subject"))
          (notmuch-message-headers-visible t)
          events)
      (emacsvox-notmuch-test--insert-quote-mail
       "Apricot" '((:id 1 :content-type "text/plain" :content "Message text")))
      (let ((position (emacsvox-notmuch-test--find-text "Apricot")))
        (cl-letf (((symbol-function 'emacsvox-aural-submit)
                   (emacsvox-test--notmuch-submission-recorder
                    (lambda (event) (push event events)))))
          (dolist (enabled '(nil t))
            (setq events nil)
            (call-interactively (key-binding "h"))
            (should (eq (notmuch-show-headers-visible-p) enabled))
            (should-not (invisible-p position))
            (should (equal events '((speak "No additional headers"))))))))))

(ert-deftest emacsvox-notmuch-headers-follow-message-visibility ()
  "The header key reports a visible change or the setting for next opening."
  (with-temp-buffer
    (notmuch-show-mode)
    (let ((notmuch-message-headers '("Subject" "From"))
          (notmuch-message-headers-visible t)
          (emacsvox-speak-messages nil)
          events facts)
      (emacsvox-notmuch-test--insert-quote-mail
       "Headline" '((:id 1 :content-type "text/plain" :content "Text")))
      (goto-char (point-min))
      (let* ((message (notmuch-show-get-message-properties))
             (start (overlay-start (plist-get message :headers-overlay)))
             (record (emacsvox-test--notmuch-submission-recorder
                      (lambda (event) (push event events)))))
        (should-not (invisible-p start))
        (cl-letf (((symbol-function 'emacsvox-aural-submit)
                   (lambda (text &rest args)
                     (setq facts (plist-get args :facts))
                     (apply record text args))))
          (dolist (case '((close-object "Headers hidden" hide folded)
                          (open-object "Headers shown" show expanded)
                          (off "Headers off when opened" hide folded)
                          (on "Headers on when opened" show folded)))
            (when (eq (car case) 'off)
              (notmuch-show-toggle-message)
              (should-not (notmuch-show-message-visible-p)))
            (setq events nil)
            (call-interactively (key-binding "h"))
            (should (eq (not (invisible-p start))
                        (eq (nth 3 case) 'expanded)))
            (should (equal (nreverse events)
                           `((icon ,(car case)) (speak ,(nth 1 case)))))
            (should (eq (plist-get facts :message-part-kind) 'header))
            (should (eq (plist-get facts :mail-action-kind) (nth 2 case)))
            (should (eq (plist-get facts :visibility) (nth 3 case)))
            (should (equal (plist-get facts :events)
                           (if (notmuch-show-message-visible-p)
                               '(visibility-changed)
                             '(state-changed)))))
          (notmuch-show-toggle-message)
          (should-not (invisible-p start)))))))

(ert-deftest emacsvox-notmuch-single-quotation-key ()
  "J toggles one quote, including a one-line quote or a native excerpt."
  (dolist (html '(nil t))
    (with-temp-buffer
      (notmuch-show-mode)
      (let ((notmuch-wash-citation-lines-prefix 0)
            (notmuch-wash-citation-lines-suffix 0)
            spoken)
        (emacsvox-notmuch-test--insert-quote-mail
         "quoted" (list (list :id 1 :content-type (if html "text/html" "text/plain")
                              :content (if html
                                           "<blockquote><a href='https://example.invalid'>First</a></blockquote><p>Reply</p><blockquote>Second</blockquote>"
                                         "> First\n> more\nReply\n> Second\n"))))
        (let ((before (buffer-substring-no-properties (point-min) (point-max))))
          (cl-letf (((symbol-function 'emacsvox-aural-submit)
                     (lambda (text &rest _) (setq spoken text))))
            (should (eq (key-binding "j") #'notmuch-jump-search))
            (dolist (text (list (if html "First" "more citation lines") "Second"))
              (emacsvox-notmuch-test--find-text text)
              (call-interactively (key-binding "J"))
              (should (equal spoken "Quotation hidden"))
              (should (looking-at-p "\\[Quoted text\\]"))
              (should-not (invisible-p (point)))
              (should (equal (notmuch-show-get-message-id t) "quoted"))
              (should (invisible-p (emacsvox-notmuch-test--find-text text)))
              (should-not (invisible-p (emacsvox-notmuch-test--find-text "Reply")))
              (emacsvox-notmuch-test--find-text "[Quoted text]")
              (forward-char 3)
              (call-interactively (key-binding "J"))
              (should (equal spoken "Quotation restored"))
              (should (equal before (buffer-substring-no-properties (point-min) (point-max))))
              (should-not (invisible-p (emacsvox-notmuch-test--find-text text))))
            (emacsvox-notmuch-test--find-text "Reply")
            (call-interactively (key-binding "J"))
            (should (equal spoken "No quotation here"))))))))

(ert-deftest emacsvox-notmuch-folded-quotation-spends-no-page-budget ()
  "Long hidden quotes leave the speech budget available for inline answers."
  (with-temp-buffer
    (insert "Above\n" (make-string 20000 ?>) "\nBelow\n")
    (overlay-put (make-overlay 7 20008) 'invisible t)
    (should (equal (emacsvox-notmuch--bounded-source-range
                    (point-min) (point-max) "visible page" 80 80)
                   "Above\nBelow\n"))))

(ert-deftest emacsvox-notmuch-toggle-plain-quotations ()
  "Hide interleaved citations in one message and restore native excerpts."
  (dolist (open '(nil t))
    (with-temp-buffer
      (notmuch-show-mode)
      (emacsvox-notmuch-test--insert-quote-mail
       "first"
       (list (list :id 1 :content-type "text/plain" :content
                   (concat "> old question\nNew answer\n"
                           (mapconcat (lambda (i) (format ">> nested %d" i))
                                      (number-sequence 1 10) "\n")
                           "\nLast answer\n"))
             '(:id 2 :content-type "text/plain" :filename "sample.txt"
               :content "> attached text\n")))
      (emacsvox-notmuch-test--insert-quote-mail
       "second" '((:id 1 :content-type "text/plain" :content "> other message\n")))
      (emacsvox-notmuch-test--find-text "more citation lines")
      (let* ((button (button-at (point)))
             (native (button-get button 'overlay))
             spoken)
        (when open (button-activate button))
        (emacsvox-notmuch-test--find-text "old question")
        (cl-letf (((symbol-function 'emacsvox-aural-submit)
                   (lambda (text &rest _) (setq spoken text))))
          (call-interactively (key-binding (kbd "C-c C-q")))
          (should (equal spoken "Quoted text hidden"))
          (should (equal (notmuch-show-get-message-id t) "first"))
          (should-not (invisible-p (point)))
          (dolist (text '("old question" "nested 1" "nested 5" "nested 10"
                          "more citation lines"))
            (should (invisible-p (emacsvox-notmuch-test--find-text text))))
          (dolist (text '("New answer" "Last answer" "sample.txt"
                          "attached text" "other message"))
            (should-not (invisible-p (emacsvox-notmuch-test--find-text text))))
          (emacsvox-notmuch-test--find-text "Last answer")
          (emacsvox-notmuch-toggle-quotations)
          (should (equal spoken "Previous quotation view restored"))
          (should-not (invisible-p (emacsvox-notmuch-test--find-text "old question")))
          (should-not (invisible-p (button-start button)))
          (should (eq (not open) (overlay-get native 'invisible)))
          (should (eq (not open)
                      (invisible-p (emacsvox-notmuch-test--find-text "nested 5")))))))))

(ert-deftest emacsvox-notmuch-toggle-html-quotations ()
  "Fold SHR blockquotes, preserving inline replies and the hidden alternative."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (notmuch-show-mode)
      (let ((shr-width 32) (shr-use-fonts (display-graphic-p))
            (notmuch-multipart/alternative-discouraged '("text/plain"))
            (notmuch-show-all-multipart/alternative-parts nil)
            spoken)
        (emacsvox-notmuch-test--insert-quote-mail
         "html" '((:id 1 :content-type "multipart/alternative"
                   :content
                   ((:id 2 :content-type "text/plain" :content "> hidden alternative\n")
                    (:id 3 :content-type "text/html" :content
                     "<p>Before</p><blockquote>First question with enough words to wrap across lines<blockquote>Nested question</blockquote></blockquote><p>Middle reply</p><blockquote>Last question</blockquote><p>After</p>")))))
        (let ((before (buffer-string))
              (before-overlays (overlays-in (point-min) (point-max))))
          (emacsvox-notmuch-test--find-text "Before")
          (cl-letf (((symbol-function 'emacsvox-aural-submit)
                     (lambda (text &rest _) (setq spoken text))))
            (call-interactively (key-binding (kbd "C-c C-q")))
            (should (equal spoken "Quoted text hidden"))
            (redisplay t)
            (dolist (text '("First" "wrap" "Nested" "Last question"))
              (should (invisible-p (emacsvox-notmuch-test--find-text text))))
            (dolist (text '("Before" "Middle reply" "After"))
              (should-not (invisible-p (emacsvox-notmuch-test--find-text text))))
            (when (display-graphic-p)
              (emacsvox-notmuch-test--find-text "Before")
              (let (rows)
                (cl-letf (((symbol-function 'emacsvox-aural-submit)
                           (lambda (text &rest _)
                             (with-temp-buffer
                               (insert text)
                               (tts--delete-invisible-text)
                               (push (buffer-substring-no-properties (point-min) (point-max))
                                     rows))))
                          ((symbol-function 'emacsvox-icon) #'ignore))
                  (dotimes (_ 4)
                    (redisplay t)
                    (funcall-interactively (key-binding (kbd "<down>")) 1 t)))
                (should (equal (seq-filter (lambda (s) (string-match-p "[[:alpha:]]" s))
                                           (mapcar #'string-trim (nreverse rows)))
                               '("Middle reply" "After")))))
            (emacsvox-notmuch-toggle-quotations)
            (should (equal spoken "Previous quotation view restored"))
            (should (equal-including-properties before (buffer-string)))
            (should (null (cl-set-exclusive-or
                           before-overlays (overlays-in (point-min) (point-max)))))
            (should-not (invisible-p (emacsvox-notmuch-test--find-text "Nested")))
            (call-interactively (key-binding "J"))
            (should (equal spoken "Quotation hidden"))
            (should (looking-at-p "\\[Quoted text\\]"))
            (should (invisible-p (emacsvox-notmuch-test--find-text "First")))
            (should-not (invisible-p (emacsvox-notmuch-test--find-text "Last question")))
            (emacsvox-notmuch-test--find-text "[Quoted text]")
            (call-interactively (key-binding "J"))
            (should (equal spoken "Quotation restored"))
            (should (equal-including-properties before (buffer-string)))))))))

(ert-deftest emacsvox-notmuch-opening-thread-prefers-first-matching-unread ()
  "Thread entry follows display order and preserves the query and tags."
  (dolist (unread '(t nil))
    (with-temp-buffer
      (setq major-mode 'notmuch-show-mode)
      (let (starts tags-before spoken-id)
        ;; Thread order need not be date order. Hidden and nonmatching unread
        ;; messages must not displace a message selected by this search.
        (dolist (row '(("read-root" 100 t t nil)
                       ("unmatched-unread" 500 nil t t)
                       ("hidden-unread" 600 t nil t)
                       ("first-unread" 250 t t t)
                       ("newer-unread" 300 t t t)
                       ("older-unread" 200 t t t)
                       ("read-reply" 400 t t nil)))
          (let ((start (emacsvox-notmuch-test--insert-rendered-show-message
                        (nth 0 row) (nth 3 row))))
            (push (cons (nth 0 row) start) starts)
            (save-excursion
              (goto-char start)
              (notmuch-show-set-prop :timestamp (nth 1 row))
              (notmuch-show-set-prop :match (nth 2 row))
              (notmuch-show-set-prop
               :tags (when (and (nth 4 row)
                                (or unread (not (nth 2 row))
                                    (not (nth 3 row))))
                       '("unread"))))))
        (notmuch-show-mapc
         (lambda () (push (copy-sequence (notmuch-show-get-tags)) tags-before)))
        (goto-char (cdr (assoc "read-reply" starts)))
        (notmuch-show-goto-first-wanted-message)
        (cl-letf (((symbol-function 'emacsvox-notmuch--submit-show-message)
                   (lambda (message &rest _)
                     (setq spoken-id (plist-get message :id)))))
          (emacsvox-notmuch--show-feedback))
        (should (equal (notmuch-show-get-message-id t)
                       (if unread "first-unread" "read-root")))
        (should (equal spoken-id (notmuch-show-get-message-id t)))
        (let (tags-after)
          (notmuch-show-mapc
           (lambda () (push (copy-sequence (notmuch-show-get-tags)) tags-after)))
          (should (equal tags-before tags-after)))))))

(ert-deftest emacsvox-notmuch-opening-thread-speaks-semantic-message ()
  "Opening a search result selects the line before the message body."
  (with-temp-buffer
    (setq major-mode 'notmuch-show-mode)
    (insert "Summary\nSubject: Project update\nFrom: Alice\n")
    (goto-char (point-min))
    (forward-line 1)
    (let ((headers-start (point)))
      (forward-line 2)
      (let ((headers-overlay (make-overlay headers-start (point))))
        (insert "\n")
        (let ((multipart-button
               (notmuch-show-insert-part-header
                1 "multipart/alternative" "multipart/alternative")))
          (put-text-property
           (button-start multipart-button) (button-end multipart-button)
           :notmuch-part '(:content-type "multipart/alternative")))
        (let ((html-button
               (notmuch-show-insert-part-header
                2 "text/html" "text/html")))
          (put-text-property
           (button-start html-button) (button-end html-button)
           :notmuch-part '(:content-type "text/html"))
          (let ((hidden-start (point)))
            (insert "<p>Hidden HTML alternative</p>\n")
            (overlay-put
             (make-overlay hidden-start (point))
             'invisible t)))
        (let ((plain-button
               (notmuch-show-insert-part-header
                3 "text/plain" "text/plain")))
          (put-text-property
           (button-start plain-button) (button-end plain-button)
           :notmuch-part '(:content-type "text/plain")))
        (insert "  Message body\n")
        (let ((message (list :headers-overlay headers-overlay :message-visible t))
              (extent (cons (point-min) (point-max)))
              captured)
          (goto-char (point-min))
          (cl-letf (((symbol-function 'notmuch-show-get-message-properties)
                     (lambda () message))
                    ((symbol-function 'notmuch-show-message-extent)
                     (lambda () extent))
                    ((symbol-function
                      'emacsvox-notmuch--submit-show-message)
                     (lambda (&rest arguments)
                       (setq captured arguments))))
            (emacsvox-notmuch--show-feedback))
          (should
           (save-excursion
             (forward-line 1)
             (skip-chars-forward " \t")
             (looking-at-p "Message body")))
          (should
           (equal
            (substring-no-properties (nth 1 captured))
            "  Message body"))
          (should (eq (nth 0 captured) message))
          (should
           (equal
            (plist-get (nth 2 captured) :events)
            '(message-opened)))
          (should (eq (nth 3 captured) 'state-change))
          (should (eq (nth 4 captured) 'open-object)))))))

(ert-deftest emacsvox-notmuch-opening-thread-is-one-native-submission ()
  "View opening, message status, content, and attachment share one submission."
  (let ((emacsvox-aural-enabled-feature-fragments
         '(mail-message-status-cues))
        (calls 0)
        captured)
    (cl-letf
        (((symbol-function 'emacsvox-aural-submit)
          (lambda (content &rest arguments)
            (cl-incf calls)
            (setq captured (cons content arguments))
            'submission)))
      (emacsvox-notmuch--submit-show-message
       emacsvox-notmuch-test--show-message
       "Message body"
       (emacsvox-notmuch-message-facts
        emacsvox-notmuch-test--show-message 'message-opened)
       'state-change
       'open-object))
    (should (= calls 1))
    (pcase-let* ((`(,content . ,arguments) captured)
                 (facts (plist-get arguments :facts))
                 (actions
                  (plist-get arguments :compatibility-actions)))
      (should (string-suffix-p "\nMessage body" content))
      (should (equal (plist-get facts :events) '(message-opened)))
      (should
       (equal
        (plist-get facts :states)
        '(unread flagged has-attachments)))
      (should (eq (plist-get arguments :module) 'notmuch))
      (should (eq (plist-get arguments :occasion) 'state-change))
      (should
       (equal
        (mapcar
         (lambda (action)
           (list
            (emacsvox-aural-compatibility-action-value action)
            (emacsvox-aural-compatibility-action-phase action)))
         actions)
        '((open-object before)
          (mail-unread before)
          (mark-object before)
          (mail-has-attachment before)))))))

(ert-deftest emacsvox-notmuch-body-position-keeps-attachment-fallback ()
  "An attachment-only message selects its actionable leaf-part button."
  (with-temp-buffer
    (setq major-mode 'notmuch-show-mode)
    (insert "Summary\nFrom: Alice\n")
    (goto-char (point-min))
    (forward-line 1)
    (let ((headers-overlay (make-overlay (point) (line-end-position 2))))
      (goto-char (overlay-end headers-overlay))
      (insert "\n")
      (let ((attachment-button
             (notmuch-show-insert-part-header
              2 "application/pdf" "application/pdf" "report.pdf")))
        (put-text-property
         (button-start attachment-button) (button-end attachment-button)
         :notmuch-part
         emacsvox-notmuch-test--attachment)
        (let ((message (list :headers-overlay headers-overlay :message-visible t))
              (extent (cons (point-min) (point-max))) spoken)
          (goto-char (point-min))
          (cl-letf (((symbol-function 'notmuch-show-get-message-properties)
                     (lambda () message))
                    ((symbol-function 'notmuch-show-message-extent)
                     (lambda () extent))
                    ((symbol-function 'emacsvox-aural-submit)
                     (lambda (text &rest _) (push text spoken))))
            (emacsvox-notmuch--show-feedback))
          (should (= 1 (length spoken)))
          (should (string-suffix-p "Attachment report.pdf, application/pdf, 58 KiB" (car spoken)))
          (should (= (point) (button-start attachment-button))))))))

(ert-deftest emacsvox-notmuch-search-navigation-speaks-selected-result ()
  "Only the active interactive search-navigation command speaks."
  (with-temp-buffer
    (setq major-mode 'notmuch-search-mode)
    (let ((ems--interactive-fn-name 'notmuch-search-next-thread)
          (thread-ids '("first" "second"))
          (calls 0)
          events)
      (cl-letf
          (((symbol-function 'emacsvox-notmuch--current-search-thread-id)
            (lambda () (pop thread-ids)))
           ((symbol-function 'emacsvox-notmuch-speak-search-result)
            (lambda (&optional _result) (push 'result events))))
        (should
         (eq
          (emacsvox--advice-notmuch-search-next-thread-around
           (lambda ()
             (cl-incf calls)
             'moved))
          'moved))
        (should
         (eq
          (emacsvox--advice-notmuch-search-previous-thread-around
           (lambda ()
             (cl-incf calls)
             'ignored))
          'ignored)))
      (should (= calls 2))
      (should (equal events '(result))))))

(ert-deftest emacsvox-notmuch-decorated-subject-reaches-synthesis-as-names ()
  "A thinking face and three pizzas must not force Unicode fallback."
  (with-temp-buffer
    (setq major-mode 'notmuch-search-mode)
    (let ((emacsvox-notmuch-search-result-fields '(authors subject))
          (tts-stop-immediately nil) (tts-handle-unicode nil)
          (emacsvox-pronounce-table nil) (emacsvox-pronounce-personality nil)
          (subject "🤔Dinner? 🍕🍕🍕")
          observed)
      (cl-letf (((symbol-function 'tts--protocol-sync) #'ignore)
                ((symbol-function 'tts--protocol-dispatch) #'ignore)
                ((symbol-function 'tts-audio-format)
                 (lambda (start end)
                   (push (buffer-substring-no-properties start end) observed)))
                ((symbol-function 'tts--speak) #'tts--speak-transaction))
        (emacsvox-notmuch-speak-search-result
         (list :authors "Pizza offers" :subject subject
               :matched 1 :total 1 :tags nil)))
      (should (equal (mapconcat #'identity (nreverse observed) "")
                     "Pizza offers, thinking face Dinner? pizza pizza pizza"))
      (should (equal subject "🤔Dinner? 🍕🍕🍕")))))

(ert-deftest emacsvox-notmuch-search-navigation-announces-boundaries ()
  "Search navigation announces rather than rereads its boundary result."
  (dolist
      (case
       '((notmuch-search-next-thread
          emacsvox--advice-notmuch-search-next-thread-around
          ("last" nil)
          "End of search results")
         (notmuch-search-previous-thread
          emacsvox--advice-notmuch-search-previous-thread-around
          ("first" "first")
          "Beginning of search results")))
    (with-temp-buffer
      (setq major-mode 'notmuch-search-mode)
      (let ((ems--interactive-fn-name (nth 0 case))
            (thread-ids (copy-sequence (nth 2 case)))
            (calls 0)
            events)
        (cl-letf
            (((symbol-function 'emacsvox-notmuch--current-search-thread-id)
              (lambda () (pop thread-ids)))
             ((symbol-function 'emacsvox-notmuch-speak-search-result)
              (lambda (&optional _result) (push '(result) events)))
             ((symbol-function 'emacsvox-aural-submit)
              (emacsvox-test--notmuch-submission-recorder
               (lambda (event) (push event events)))))
          (should
           (eq
            (funcall
             (nth 1 case)
             (lambda ()
               (cl-incf calls)
               'unchanged))
            'unchanged)))
        (should (= calls 1))
        (should
         (equal
          (nreverse events)
          `((icon warn-user)
            (speak ,(nth 3 case)))))))))

(ert-deftest emacsvox-notmuch-search-keys-empty ()
  "Every deliberate search step reports an empty completed list once."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (notmuch-search-mode)
      (let ((inhibit-read-only t)
            events)
        (insert "End of search results.\n")
        (goto-char (point-min))
        (cl-letf (((symbol-function 'emacsvox-aural-submit)
                   (emacsvox-test--notmuch-submission-recorder
                    (lambda (event) (push event events)))))
          (dolist (emacsvox-speak-messages '(nil t))
            (dolist (key '("<" ">" "n" "p" "SPC" "b" "DEL" "RET" "RET"))
              (ert-info (key)
                (setq events nil)
                (call-interactively (key-binding (kbd key)))
                (should (equal (nreverse events)
                               '((icon warn-user) (speak "No search results"))))))))))))

(ert-deftest emacsvox-notmuch-search-keys-page-and-open ()
  "Page commands read the destination or boundary, including repeated Return."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (notmuch-search-mode)
      (let ((inhibit-read-only t)
            (emacsvox-notmuch-search-result-fields '(subject))
            (emacsvox-notmuch-search-status-icons '(("unread" . mail-unread)))
            (emacsvox-speak-messages nil)
            events)
        (emacsvox-notmuch-test--insert-search-result
         "First" '(:thread "first" :subject "Apple"))
        (emacsvox-notmuch-test--insert-search-result
         "Last" '(:thread "last" :subject "Pear" :tags ("unread")))
        (insert "End of search results.\n")
        (goto-char (point-min))
        (cl-letf (((symbol-function 'emacsvox-aural-submit)
                   (emacsvox-test--notmuch-submission-recorder
                    (lambda (event) (push event events)))))
          (dolist (case '(("SPC" (icon mail-unread) (speak "Pear"))
                          ("SPC" (icon warn-user) (speak "End of search results"))
                          ("DEL" (speak "Apple"))
                          ("b" (icon warn-user) (speak "Beginning of search results"))
                          (">" (icon mail-unread) (speak "Pear"))
                          ("n" (icon warn-user) (speak "End of search results"))
                          ("RET" (icon warn-user) (speak "End of search results"))
                          ("RET" (icon warn-user) (speak "End of search results"))))
            (ert-info ((car case))
              (setq events nil)
              (call-interactively (key-binding (kbd (car case))))
              (should (equal (nreverse events) (cdr case))))))))))

(ert-deftest emacsvox-notmuch-search-navigation-detects-real-boundaries ()
  "Actual Notmuch movement functions expose both search boundaries."
  (with-temp-buffer
    (let ((first-start (point)))
      (insert "First result\n")
      (put-text-property
       first-start (point) 'notmuch-search-result '(:thread "first")))
    (let ((last-start (point)))
      (insert "Last result\n")
      (put-text-property
       last-start (point) 'notmuch-search-result '(:thread "last"))
      (insert "End of search results.\n")
      (setq major-mode 'notmuch-search-mode)
      (goto-char (point-min))
      (let ((ems--interactive-fn-name
             'notmuch-search-previous-thread)
            events)
        (cl-letf
            (((symbol-function 'emacsvox-aural-submit)
              (emacsvox-test--notmuch-submission-recorder
               (lambda (event) (push event events)))))
          (notmuch-search-previous-thread)
          (should
           (equal
            (nreverse events)
            '((icon warn-user)
              (speak "Beginning of search results"))))
          (setq events nil
                ems--interactive-fn-name 'notmuch-search-next-thread)
          (goto-char last-start)
          (notmuch-search-next-thread)
          (should
           (equal
            (nreverse events)
            '((icon warn-user)
              (speak "End of search results")))))))))

(ert-deftest emacsvox-notmuch-show-navigation-selects-and-speaks-message-body ()
  "Active show navigation selects the message body before speaking."
  (with-temp-buffer
    (setq major-mode 'notmuch-show-mode)
    (let ((ems--interactive-fn-name 'notmuch-show-next-open-message)
          (message-ids '("first" "second"))
          (calls 0)
          events)
      (cl-letf
          (((symbol-function 'emacsvox-notmuch--current-show-message-id)
            (lambda () (pop message-ids)))
           ((symbol-function 'emacsvox-notmuch--move-to-message-body)
            (lambda () (push 'body events) nil))
           ((symbol-function 'emacsvox-notmuch--landed-body-line)
            (lambda () "Message body"))
           ((symbol-function 'emacsvox-notmuch-speak-show-message)
            (lambda (&optional _message body-line)
              (push (list 'message body-line) events))))
        (emacsvox--advice-notmuch-show-next-open-message-around
         (lambda ()
           (cl-incf calls)
           'moved))
        (emacsvox--advice-notmuch-show-previous-open-message-around
         (lambda ()
           (cl-incf calls)
           'unchanged)))
      (should (= calls 2))
      (should
       (equal
        (nreverse events)
        '(body (message "Message body")))))))

(ert-deftest emacsvox-notmuch-show-next-navigation-announces-thread-end ()
  "Forward navigation should not reread the final message."
  (dolist
      (case
       '((notmuch-show-next-open-message
          emacsvox--advice-notmuch-show-next-open-message-around)
         (notmuch-show-next-message
          emacsvox--advice-notmuch-show-next-message-around)
         (notmuch-show-next-matching-message
          emacsvox--advice-notmuch-show-next-matching-message-around)))
    (with-temp-buffer
      (setq major-mode 'notmuch-show-mode)
      (let ((ems--interactive-fn-name (car case))
            (calls 0)
            events)
        (cl-letf
            (((symbol-function 'emacsvox-notmuch--current-show-message-id)
              (lambda () "last"))
             ((symbol-function 'emacsvox-notmuch--move-to-message-body)
              (lambda () (push '(body) events)))
             ((symbol-function 'emacsvox-notmuch-speak-show-message)
              (lambda (&optional _message) (push '(message) events)))
             ((symbol-function 'emacsvox-aural-submit)
              (emacsvox-test--notmuch-submission-recorder
               (lambda (event) (push event events)))))
          (should
           (eq
            (funcall
             (cadr case)
             (lambda ()
               (cl-incf calls)
               'at-end))
            'at-end)))
        (should (= calls 1))
        (should
         (equal
          (nreverse events)
          '((icon select-object)
            (speak "End of thread"))))))))

(ert-deftest emacsvox-notmuch-show-previous-navigation-announces-thread-start ()
  "Backward navigation should not reread the first message."
  (dolist
      (case
       '((notmuch-show-previous-open-message
          emacsvox--advice-notmuch-show-previous-open-message-around)
         (notmuch-show-previous-message
          emacsvox--advice-notmuch-show-previous-message-around)))
    (with-temp-buffer
      (setq major-mode 'notmuch-show-mode)
      (let ((ems--interactive-fn-name (car case))
            (calls 0)
            events)
        (cl-letf
            (((symbol-function 'emacsvox-notmuch--current-show-message-id)
              (lambda () "first"))
             ((symbol-function 'notmuch-show-move-to-message-top)
              (lambda () (push '(top) events)))
             ((symbol-function 'emacsvox-notmuch--move-to-message-body)
              (lambda () (push '(body) events)))
             ((symbol-function 'emacsvox-notmuch-speak-show-message)
              (lambda (&optional _message) (push '(message) events)))
             ((symbol-function 'emacsvox-aural-submit)
              (emacsvox-test--notmuch-submission-recorder
               (lambda (event) (push event events)))))
          (should
           (eq
            (funcall
             (cadr case)
             (lambda ()
               (cl-incf calls)
               'at-start))
            'at-start)))
        (should (= calls 1))
        (should
         (equal
          (nreverse events)
          '((top)
            (icon select-object)
            (speak "Beginning of thread"))))))))

(ert-deftest emacsvox-notmuch-boundary-preserves-the-reading-window ()
  "A failed move from the middle of a message preserves point and the viewport."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (notmuch-show-mode)
      (emacsvox-notmuch-test--insert-quote-mail
       "Only message"
       (list (list :id 1 :content-type "text/plain"
                   :content (mapconcat #'number-to-string (number-sequence 1 200) "\n"))))
      (emacsvox-notmuch-test--find-text "110")
      (forward-char 2)
      (recenter)
      (redisplay t)
      (let ((origin (point)) (start (window-start))
            (current-prefix-arg nil))
        (dolist (key '("p" "n" "P" "N"))
          (let (said)
            (cl-letf (((symbol-function 'emacsvox-aural-submit)
                       (lambda (text &rest _) (push text said))))
              (call-interactively (key-binding key))
              (redisplay t))
            (should (equal said (if (member key '("p" "P"))
                                    '("Beginning of thread")
                                  '("End of thread"))))
            (should (= origin (point)))
            (should (= start (window-start)))))))))

(ert-deftest emacsvox-notmuch-show-navigation-can-return-from-message-bodies ()
  "Previous navigation should cross messages after body positioning."
  (dolist
      (commands
       '((notmuch-show-next-open-message
          notmuch-show-previous-open-message)
         (notmuch-show-next-message
          notmuch-show-previous-message)))
    (let ((buffer (generate-new-buffer " *emacsvox-notmuch-navigation*")))
      (unwind-protect
          (save-window-excursion
            (switch-to-buffer buffer)
            (setq major-mode 'notmuch-show-mode)
            (cl-labels
                ((insert-message
                  (id)
                  (let ((start (point-marker)))
                    (insert (format "Message %s\n" id))
                    (let ((headers-start (point-marker)))
                      (insert "From: Test Sender\n")
                      (let ((headers-end (point-marker)))
                        (insert "\n")
                        (let ((body-start (point-marker)))
                          (insert (format "Body %s\n" id))
                          (let* ((end (point-marker))
                                 (headers-overlay
                                  (make-overlay headers-start headers-end))
                                 (message-overlay
                                  (make-overlay headers-start end))
                                 (properties
                                  (list
                                   :id id
                                   :headers '(:From "Test Sender")
                                   :headers-overlay headers-overlay
                                   :message-overlay message-overlay
                                   :message-visible t)))
                            (put-text-property
                             start end :notmuch-message-extent
                             (cons start end))
                            (put-text-property
                             start (1+ start)
                             :notmuch-message-properties properties)
                            body-start)))))))
              (insert-message "first")
              (insert-message "second"))
            (goto-char (point-min))
            (cl-letf
                (((symbol-function 'emacsvox-notmuch-speak-show-message)
                  #'ignore))
              (funcall-interactively (car commands))
              (should
               (save-excursion
                 (forward-line 1)
                 (looking-at-p "Body second")))
              (should
               (equal
                (plist-get
                 (notmuch-show-get-message-properties) :id)
                "second"))
              (funcall-interactively (cadr commands))
              (should
               (save-excursion
                 (forward-line 1)
                 (looking-at-p "Body first")))
              (should
               (equal
                (plist-get
                 (notmuch-show-get-message-properties) :id)
                "first"))))
        (when (buffer-live-p buffer)
          (kill-buffer buffer))))))

(ert-deftest emacsvox-notmuch-tree-process-finishes-after-the-last-reply ()
  "New data and an exit during split preview must wait for the first thread."
  (require 'notmuch-tree)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (notmuch-tree-mode)
      (let* ((buffer (current-buffer))
             (process 'tree-process)
             (parser (generate-new-buffer " *tree-parser*"))
             (properties (list (cons 'parse-buf parser)
                               (cons 'sub-sentinel #'notmuch-tree-process-sentinel)))
             (notmuch-tree-target-msg nil)
             (notmuch-tree-open-target t)
             (notmuch-hl-line nil)
             exits
             (notmuch-tree-process-exit-functions
              (list (lambda (_proc)
                      (push (buffer-substring-no-properties (point-min) (point-max))
                            exits)))))
        (cl-labels ((msg (name)
                      (list :id name :match t :date_relative "today"
                            :headers (list :From (format "%s <%s@example.org>" name name)
                                           :Subject "Lunch"))))
          (unwind-protect
              (emacsvox-notmuch-test--with-fake-search-process
                  (process buffer properties 'exit 0)
                (cl-letf (((symbol-function 'notmuch-tree-show-message-in)
                           (lambda ()
                             ;; Reenter the real parser without a timer.  Stop
                             ;; here if the sentinel killed the parser early.
                             (notmuch-tree-process-filter
                              process (prin1-to-string (list (list (msg "Cara")))))
                             (notmuch-tree-process-filter process ")")
                             (notmuch-start-notmuch-sentinel process "finished\n")
                             (should (buffer-live-p parser)))))
                  (notmuch-tree-process-filter
                   process (concat "(" (prin1-to-string
                                        (list (list (msg "Alice")
                                                    (list (list (msg "Ben"))))))))
                  (should-not (buffer-live-p parser))
                  (should (= 1 (length exits)))
                  (let ((text (car exits)))
                    (should (< (string-search "Alice" text) (string-search "Ben" text)
                               (string-search "Cara" text)
                               (string-search "End of search results." text))))))
            (when (buffer-live-p parser) (kill-buffer parser))))))))

(ert-deftest emacsvox-notmuch-tree-scroll-with-no-preview ()
  "Scroll keys explain a missing message window without a movement cue."
  (require 'emacsvox-test-speech)
  (require 'notmuch-tree)
  (with-temp-buffer
    (notmuch-tree-mode)
    (dolist (key '("SPC" "DEL"))
      (pcase-let ((`(,wire ,plans ,_ ,_)
                   (emacsvox-test--command-output (key-binding (kbd key)))))
        (should (= 1 (length plans)))
        (should (string-search "No message window" wire))
        (should-not (string-search "/scroll." wire))))))

(ert-deftest emacsvox-notmuch-tree-scroll-and-advance ()
  "Space can open the next message or stay on the end marker."
  ;; Notmuch tests visibility in the live preview before deciding to scroll.
  (skip-unless (display-graphic-p))
  (require 'emacsvox-test-speech)
  (require 'notmuch-tree)
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (notmuch-tree-mode)
      (let* ((tree (current-buffer))
             (emacsvox-speak-messages nil)
             (notmuch-tree-target-msg "found")
             (notmuch-show-mark-read-tags nil)
             (alice '(:id "a" :match t :date_relative "today"
                      :headers (:From "Alice" :Subject "Coffee")
                      :body ((:id 1 :content-type "text/plain" :content "First."))))
             (ben '(:id "b" :match t :date_relative "today" :tags ("unread")
                    :headers (:From "Ben" :Subject "Lunch")
                    :body ((:id 1 :content-type "text/plain" :content "Second.")))))
        (let ((inhibit-read-only t))
          (notmuch-tree-insert-forest (list (list (list alice)) (list (list ben))))
          (goto-char (point-max))
          (insert "End of search results.\n"))
        (goto-char (point-min))
        (cl-letf (((symbol-function 'notmuch--run-show)
                   (lambda (query &rest _) (copy-tree (if (member "id:a" query) alice ben)))))
          (unwind-protect
              (dolist (step '(("DEL" "Beginning of message" open)
                              ("SPC" "Ben" next) ("SPC" "End of search results")
                              ("SPC" "End of search results")))
                (when (eq (nth 2 step) 'open) (notmuch-tree-show-message-in))
                (pcase-let* ((`(,wire ,plans ,history ,_)
                              (emacsvox-test--command-output (key-binding (kbd (car step))))))
                  (should (eq tree (current-buffer)))
                  (should (= (length plans) 1))
                  (should (string-search (cadr step) wire))
                  (should (string-search (cadr step) history))
                  (when (eq (nth 2 step) 'next)
                    (should (equal "b" (notmuch-tree-get-message-id t)))
                    (should (string-search "/mail-unread." wire))
                    (should-not (string-search "/scroll." wire)))))
            (notmuch-tree-close-message-window)))))))

(ert-deftest emacsvox-notmuch-tree-scroll-reads-just-new-lines ()
  "Read only the newly exposed preview text, in either direction."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-test-speech)
  (require 'notmuch-tree)
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (notmuch-tree-mode)
      (let* ((tree (current-buffer))
             (preview (generate-new-buffer " *Notmuch preview*"))
             (window (split-window-below))
             (emacsvox-notmuch-automatic-total-character-limit 60))
        (unwind-protect
            (progn
              (setq-local notmuch-tree-message-window window)
              (setq-local notmuch-tree-message-buffer preview)
              (with-current-buffer preview
                (dotimes (i 240)
                  (insert (format "Row%03d " i) (propertize "Folded" 'invisible t)
                          (propertize "Masked" 'secret ?*) " end.\n"))
                (notmuch-show-mode)
                (goto-char (point-min)))
              (set-window-buffer window preview)
              (redisplay t)
              (dolist (key '("SPC" "SPC" "DEL"))
                (pcase-let* ((start (window-start window)) (end (window-end window t))
                             (`(,wire ,plans ,history ,log)
                              (emacsvox-test--command-output (key-binding (kbd key))))
                             (facts (emacsvox-aural-concrete-plan-facts (car plans))))
                  (redisplay t)
                  (should (eq tree (current-buffer)))
                  (should (eq tree (window-buffer)))
                  (should (string-search "/scroll." wire))
                  (should-not (string-match-p "Folded" (concat wire history log)))
                  (emacsvox-test--check-live-only (list wire plans history log) "Masked")
                  (should (eq 'scroll (plist-get facts :mail-action-kind)))
                  (should (eq 'tree (plist-get facts :mail-view-kind)))
                  (should (string-search ":mail-view-kind tree" history))
                  (should (eq 'page (plist-get facts :message-part-kind)))
                  (should (= 1 (length plans)))
                  (with-current-buffer preview
                    (let* ((back (equal key "DEL"))
                           (new (buffer-substring-no-properties
                                 (if back (window-start window) end)
                                 (if back start (window-end window t))))
                           (expected (split-string new "[^0-9]+" t))
                           (spoken (cl-loop for item in (split-string wire "[^a-zA-Z0-9]+" t)
                                            when (string-match-p "^Row[0-9]+$" item)
                                            collect (substring item 3))))
                      (should (> (length expected) 3))
                      (should (equal expected spoken)))))))
          (kill-buffer preview))))))

(ert-deftest emacsvox-notmuch-tree-repeated-preview-is-still-a-boundary ()
  "Rebuilding a split preview on the first row does not advance the selection."
  (require 'emacsvox-test-speech)
  (require 'notmuch-tree)
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (notmuch-tree-mode)
      (let* ((tree (current-buffer))
             (notmuch-tree-target-msg "found")
             (notmuch-show-mark-read-tags nil)
             (msg '(:id "a" :match t :date_relative "today"
                    :headers (:From "Alice" :Subject "Coffee")
                    :body ((:id 1 :content-type "text/plain" :content "Here.")))))
        (let ((inhibit-read-only t))
          (notmuch-tree-insert-forest (list (list (list msg)))))
        (goto-char (point-min))
        (cl-letf (((symbol-function 'notmuch--run-show) (lambda (&rest _) (copy-tree msg))))
          (unwind-protect
              (progn
                (notmuch-tree-show-message-in)
                (dolist (key '("p" "P"))
                  (let ((wire (car (emacsvox-test--command-output (key-binding key)))))
                    (should (eq tree (current-buffer)))
                    (should (window-live-p notmuch-tree-message-window))
                    (should (string-search "Beginning of search results" wire))
                    (should-not (string-search "Coffee" wire)))))
            (notmuch-tree-close-message-window)))))))

(ert-deftest emacsvox-notmuch-tree-previous-thread-reaches-the-first-row ()
  "Read the first thread once before leaving a standalone Tree."
  (require 'emacsvox-test-speech)
  (require 'notmuch-tree)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((parent (current-buffer))
            (notmuch-tree-target-msg "found")
            (notmuch-tree-outline-enabled nil)
            (notmuch-tree-outline-visibility nil)
            (emacsvox-speak-messages nil))
        (dolist (case '(standalone outline parent))
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (notmuch-tree-mode)
            (let ((tree (current-buffer))
                  (command (if (eq case 'outline) #'notmuch-tree-outline-previous-thread
                             (key-binding (kbd "M-p")))))
              (let ((inhibit-read-only t))
                (notmuch-tree-insert-forest
                 '((((:id "a" :match t :date_relative "today"
                      :headers (:From "Alice" :Subject "Orchard Pears"))))
                   (((:id "b" :match t :date_relative "today"
                      :headers (:From "Ben" :Subject "Station"))))))
                (goto-char (point-min))
                (search-forward "Pears")
                (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
                (forward-line 1))
              (should (equal "b" (notmuch-tree-get-message-id t)))
              (if (eq case 'parent)
                  (let (previous)
                    (setq-local notmuch-tree-parent-buffer parent)
                    (cl-letf (((symbol-function 'notmuch-tree-next-thread-from-search)
                               (lambda (&optional backward) (setq previous backward))))
                      (emacsvox-test--command-output command)
                      (should previous)))
                (let ((out (emacsvox-test--command-output command)))
                  (should (eq tree (window-buffer)))
                  (should (bobp))
                  (should (equal "a" (notmuch-tree-get-message-id t)))
                  (should (length= (cadr out) 1))
                  (should-not (string-search "close-object" (car out)))
                  (emacsvox-test--check-live-only out "Pears"))
                (forward-char 2)
                (emacsvox-test--command-output command)
                (should-not (buffer-live-p tree))))))))))

(ert-deftest emacsvox-notmuch-tree-reports-boundaries ()
  "The final row, end marker and trailing newline are distinct positions."
  (require 'emacsvox-test-speech)
  (require 'notmuch-tree)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (notmuch-tree-mode)
      (let ((emacsvox-speak-messages nil)
            (notmuch-tree-target-msg "found"))
        (dolist (flat '(nil t))
          (setq-local notmuch-tree-unthreaded flat)
          (dolist (empty '(nil t))
            (let ((inhibit-read-only t))
              (erase-buffer)
              (unless empty
                (notmuch-tree-insert-forest
                 '((((:id "a" :match t :date_relative "today"
                      :headers (:From "Alice" :Subject "Coffee")))))))
              (goto-char (point-max))
              (insert "End of search results.\n"))
            (dolist (step '(("p" 1 "Beginning") ("P" 1 "Beginning")
                            ("N" 2 "End") ("n" 3 "End") ("n" 3 "End" t)
                            ("RET" 2 "End") ("RET" 3 "End")
                            ("<down>" 2 "End") ("<up>" 2 "End")))
              (pcase-let ((`(,key ,line ,boundary . ,repeat) step))
                (goto-char (if (equal key "<up>") (point-max) (point-min)))
                (when (or repeat (equal key "RET"))
                  (forward-line (- line (if empty 2 1))))
                (pcase-let* ((`(,wire ,plans ,history ,_)
                              (emacsvox-test--command-output (key-binding (kbd key))))
                             (label (if empty "No search results"
                                      (concat boundary " of search results"))))
                  (should (= (cond ((and empty (member key '("N" "<down>"))) 2)
                                   (empty (max 1 (1- line)))
                                   (t line)) (line-number-at-pos)))
                  (should (string-search label wire))
                  (should (string-search "/warn-user." wire))
                  (should-not (string-search "Alice" wire))
                  (should (= 1 (length plans)))
                  (should (eq (if flat 'unthreaded 'tree)
                              (plist-get (emacsvox-aural-concrete-plan-facts
                                          (car plans)) :mail-view-kind)))
                  (should (equal '(operation-failed)
                                 (plist-get (emacsvox-aural-concrete-plan-facts
                                             (car plans)) :events)))
                  (should (string-search label history)))))))))))

(ert-deftest emacsvox-notmuch-tree-feedback-protects-the-row-and-its-own-parent ()
  "Match a reply to its actual parent, including a sender clipped in the display."
  (require 'emacsvox-test-speech)
  (require 'notmuch-tree)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (notmuch-tree-mode)
      (let ((inhibit-read-only t) (notmuch-tree-target-msg "found")
            (voice-lock-mode t)
            (emacsvox-notmuch-search-result-fields '(authors subject)))
        (cl-labels ((row (id name)
                      (list :id id :match t :date_relative "today"
                            :headers (list :From (concat name " <x@example.org>")
                                           :Subject "Basket Pears"))))
          (notmuch-tree-insert-forest
           (list (list (list (row "first" "Amy AppletreeVeryLongName")
                             (list (list (row "a" "Dan Orange"))
                                   (list (row "b" "Clare Olive")))))
                 (list (list (row "second" "Amy AppletreeVeryLongName")
                             (list (list (row "c" "Jack Brown"))))))))
        (goto-char (point-min))
        (dolist (word '("Apple" "Pears" "Orange" "Olive"))
          (search-forward word)
          (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t))
        (goto-char (point-min))
        (search-forward "Clare")
        (put-text-property (match-beginning 0) (point) 'personality 'inaudible)
        (goto-char (point-min))
        (let ((out (emacsvox-test--command-output 'notmuch-tree-next-message)))
          (emacsvox-test--check-live-only out "Orange")
          (emacsvox-test--check-live-only out "Apple"))
        (let ((out (emacsvox-test--command-output 'notmuch-tree-next-message)))
          (should-not (string-search "Clare" (car out)))
          (emacsvox-test--check-live-only out "Olive")
          (emacsvox-test--check-live-only out "Apple"))
        (emacsvox-test--command-output 'notmuch-tree-next-message)
        (should (string-search
                 "Appletree" (nth 2 (emacsvox-test--command-output 'notmuch-tree-next-message))))
        (goto-char (point-min))
        (forward-line 1)
        (let ((out (emacsvox-test--command-output 'notmuch-tree-prev-message)))
          (emacsvox-test--check-live-only out "Apple")
          (emacsvox-test--check-live-only out "Pears"))))))

(ert-deftest emacsvox-notmuch-tree-flat-list-protects-matching-columns ()
  "A repeated word in another field or on a different flat row stays independent."
  (require 'emacsvox-test-speech)
  (require 'notmuch-tree)
  (with-temp-buffer
    (notmuch-tree-mode)
    (setq-local notmuch-tree-unthreaded t)
    (let ((inhibit-read-only t) (notmuch-tree-target-msg "found")
          (emacsvox-notmuch-search-result-fields '(authors subject)))
      (notmuch-tree-insert-forest
       '((((:id "a" :match t :date_relative "today"
            :headers (:From "Beth Green <a@example.org>" :Subject "Pears"))))
         (((:id "b" :match t :date_relative "today"
            :headers (:From "Red Berry <b@example.org>" :Subject "Red Apples"))))))
      (goto-char (point-min))
      (dolist (word '("Berry" "Apples"))
        (search-forward word)
        (put-text-property (match-beginning 0) (point) 'secret t))
      (goto-char (point-min))
      (let ((out (emacsvox-test--command-output 'notmuch-tree-next-message)))
        (emacsvox-test--check-live-only out "Berry")
        (emacsvox-test--check-live-only out "Apples")
        (should (string-search "Red" (nth 2 out)))))))

(ert-deftest emacsvox-notmuch-tree-marked-message-opens-in-either-window ()
  "Show inherits only the selected sender and the subject behind an ellipsis."
  (require 'emacsvox-test-speech)
  (require 'notmuch-tree)
  (dolist (split '(nil t))
    (save-window-excursion
      (delete-other-windows)
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (notmuch-tree-mode)
        (let* ((tree (current-buffer)) (inhibit-read-only t)
               (notmuch-tree-target-msg "found")
               (notmuch-show-mark-read-tags nil)
               (notmuch-message-headers '("Subject" "To"))
               (emacsvox-notmuch-show-message-fields '(from subject))
               (msg '(:id "reply" :match t :tags ("inbox") :date_relative "today"
                      :headers (:From "Clare Olive <x@example.org>" :Subject "Re: Orchard Pears")
                      :body ((:id 1 :content-type "text/plain" :content "Body."))))
               show)
          (notmuch-tree-insert-forest
           (list (list (list '(:id "root" :match t :date_relative "today"
                               :headers (:From "Amy Apple" :Subject "Orchard Pears"))
                             (list (list (copy-tree msg)))))))
          (goto-char (point-min))
          (dolist (word '("Pears" "Olive"))
            (search-forward word)
            (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t))
          (beginning-of-line)
          (should-not (search-forward "Pears" (line-end-position) t))
          (unwind-protect
              (cl-letf (((symbol-function 'notmuch--run-show) (lambda (&rest _) (copy-tree msg)))
                        ((symbol-function 'notmuch-tree-show-out) #'ignore))
                (let ((out (emacsvox-test--command-output 'notmuch-tree-show-message
                                                         (unless split '(4)))))
                  (setq show (if split notmuch-tree-message-buffer (current-buffer)))
                  (should (eq split (eq tree (current-buffer))))
                  (dolist (word '("Olive" "Pears"))
                    (emacsvox-test--check-live-only out word)
                    (with-current-buffer show
                      (should (emacsvox-aural--marked-at-p
                               (emacsvox-notmuch-test--find-text word)))))))
            (when (and (buffer-live-p show) (not (eq show tree))) (kill-buffer show))))))))

(ert-deftest emacsvox-notmuch-tree-marks-survive-tags-and-reordered-results ()
  "Keep marks with the same message and field in Tree and the flat list."
  (require 'emacsvox-test-speech)
  (require 'notmuch-tree)
  (with-temp-buffer
    (notmuch-tree-mode)
    (let ((inhibit-read-only t) (notmuch-tree-target-msg "found")
          (emacsvox-notmuch-search-result-fields '(authors subject))
          (first '(:id "first" :match t :date_relative "today" :tags ("garden")
                   :headers (:From "Amy Apple <a@example.org>" :Subject "Orchard Pears")))
          (other '(:id "other" :match t :date_relative "today" :tags ("garden")
                   :headers (:From "Amy Apple <a@example.org>" :Subject "Orchard Pears"))))
      (notmuch-tree-insert-forest (list (list (list (copy-tree first)))
                                        (list (list (copy-tree other)))))
      (goto-char (point-min))
      (search-forward "Apple")
      (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
      (search-forward "Pears")
      (put-text-property (match-beginning 0) (point) 'secret t)
      (search-forward "garden")
      (put-text-property (match-beginning 0) (point) 'personality 'inaudible)
      (notmuch-tree-tag-update-display '("+fresh"))
      (goto-char (point-min))
      (should (member "fresh" (notmuch-tree-get-tags)))
      (dolist (word '("Apple" "Pears" "garden"))
        (search-forward word)
        (if (equal word "garden")
            (should (eq 'inaudible (get-char-property (1- (point)) 'personality)))
          (should (emacsvox-aural--marked-at-p (1- (point))))))
      (cl-letf (((symbol-function 'notmuch-tree-worker)
                 (lambda (&rest _)
                   (notmuch-tree-mode)
                   (setq-local notmuch-tree-unthreaded t)
                   (notmuch-tree-insert-forest (list (list (list (copy-tree other)))
                                                      (list (list (copy-tree first))))))))
        (notmuch-tree-refresh-view 'unthreaded))
      (goto-char (point-min))
      (let ((out (emacsvox-test--command-output 'notmuch-tree-next-message)))
        (emacsvox-test--check-live-only out "Apple")
        (emacsvox-test--check-live-only out "Pears"))
      (let ((out (emacsvox-test--command-output 'notmuch-tree-prev-message)))
        (should (string-search "Apple" (nth 2 out)))
        (should (string-search "Pears" (nth 2 out)))))))

(ert-deftest emacsvox-notmuch-tree-refresh-identifies-the-selection-once ()
  "Current-list refresh and order changes announce one row. A global refresh stays quiet."
  (require 'emacsvox-test-speech)
  (require 'notmuch-tree)
  (with-temp-buffer
    (notmuch-tree-mode)
    (let ((notmuch-tree-target-msg "found")
          (emacsvox-notmuch-search-result-fields '(authors))
          (notmuch-buffer-refresh-function #'notmuch-tree-refresh-view))
      (cl-letf (((symbol-function 'notmuch-tree-worker)
                 (lambda (&rest _)
                   (notmuch-tree-insert-forest
                    '((((:id "a" :match t :date_relative "today"
                         :headers (:From "Amy Apple <a@example.org>" :Subject "Basket"))))))
                   (goto-char (point-min)))))
        (dolist (command '(notmuch-refresh-this-buffer notmuch-tree-refresh-view
                           notmuch-tree-toggle-order notmuch-tree-toggle-hide-excluded))
          (ert-info ((symbol-name command))
            (let ((out (emacsvox-test--command-output command)))
              (should (string-search "Apple" (car out)))
              (should (= 1 (length (nth 1 out)))))))
        (let ((this-command 'notmuch-refresh-all-buffers))
          (cl-letf (((symbol-function 'emacsvox-aural-submit)
                     (lambda (&rest _) (ert-fail "Unexpected row during global refresh"))))
            (notmuch-refresh-this-buffer)
            (notmuch-tree-refresh-view)))))))

(defun emacsvox-notmuch-test--insert-tag-tree ()
  "Insert a two-message thread followed by an independent message."
  (require 'notmuch-tree)
  (notmuch-tree-mode)
  (let ((inhibit-read-only t) (notmuch-tree-target-msg "found"))
    (cl-labels ((row (id name)
                  (list :id id :match t :date_relative "today" :tags '("inbox")
                        :headers (list :From (concat name " <x@example.org>")
                                       :Subject "Orchard Pears"))))
      (notmuch-tree-insert-forest
       (list (list (list (row "first" "Amy Apple")
                         (list (list (row "next" "Ben Berry")))))
             (list (list (row "other" "Clare Olive"))))))
    (goto-char (point-max))
    (insert "End of search results.\n")
    (goto-char (point-min))))

(ert-deftest emacsvox-notmuch-tree-tags-confirm-the-actual-messages-once ()
  "Compare single, repeated and thread changes with the resulting rows."
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (emacsvox-notmuch-test--insert-tag-tree)
    (let ((changes '(("+garden") ("+garden") ("-garden") ("+garden") ("-garden")))
          (emacsvox-notmuch-search-result-fields '(authors subject)))
      (cl-letf (((symbol-function 'notmuch-read-tag-changes) (lambda (&rest _) (pop changes)))
                ((symbol-function 'notmuch-tag) #'ignore))
        (search-forward "Apple")
        (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
        (beginning-of-line)
        (dolist (step '(("+" "Added" 1) ("+" "Tags unchanged" 1)
                        ("-" "Removed" 1) ("*" "Added" 2) ("*" "Removed" 2)))
          (pcase-let* ((`(,key ,text ,count) step)
                       (out (emacsvox-test--command-output (key-binding key)))
                       (plans (nth 1 out))
                       (facts (and plans (emacsvox-aural-concrete-plan-facts (car plans)))))
            (should (= 1 (length plans)))
            (should (eq (plist-get facts :mail-view-kind) 'tree))
            (should (eq (plist-get facts :mail-action-kind) 'tag))
            (should (= count (plist-get facts :mail-messages-targeted)))
            (should (string-search text (car out)))
            (if (equal text "Tags unchanged")
                (should-not (string-search "task-done" (car out)))
              (should (string-search "task-done" (car out)))
              (if (= count 1)
                  (emacsvox-test--check-live-only out "Apple")
                (should (string-search "2 messages targeted" (car out)))))
            (when (and (equal key "*") (equal text "Added"))
              (save-excursion
                (forward-line 1)
                (should (member "garden" (notmuch-tree-get-tags)))
                (search-forward "garden" (line-end-position))
                (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
                (forward-line 1)
                (should-not (member "garden" (notmuch-tree-get-tags)))))
            (when (and (equal key "*") (equal text "Removed"))
              (emacsvox-test--check-live-only out "garden"))))
        (should-not changes)
        (should (equal (notmuch-tree-thread-mapcar #'notmuch-tree-get-tags)
                       '(("inbox") ("inbox"))))))))

(ert-deftest emacsvox-notmuch-tree-tag-menu-and-flat-list ()
  "A flat list reports only the chosen message after a successful menu action."
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (emacsvox-notmuch-test--insert-tag-tree)
    (setq-local notmuch-tree-unthreaded t)
    (let ((notmuch-tagging-keys '(("t" ("+work") "Work")))
          (choice "t") backend)
      (cl-letf (((symbol-function 'notmuch-jump)
                 (lambda (choices _prompt)
                   (when choice (funcall (nth 2 (assoc choice choices))))))
                ((symbol-function 'notmuch-tag)
                 (lambda (_query changes &rest _) (push changes backend))))
        (let* ((out (emacsvox-test--command-output (key-binding "k")))
               (plans (nth 1 out)))
          (should (= 1 (length plans)))
          (should (string-search "Added work" (car out)))
          (should (member "work" (notmuch-tree-get-tags))))
        (let ((out (emacsvox-test--command-output (key-binding "k") '(4))))
          (should (= 1 (length (nth 1 out))))
          (should (string-search "Removed work" (car out)))
          (should-not (member "work" (notmuch-tree-get-tags))))
        (setq choice nil)
        (should-not (nth 1 (emacsvox-test--command-output (key-binding "k"))))
        (should (equal backend '(("-work") ("+work"))))))))

(ert-deftest emacsvox-notmuch-tree-archive-outcomes ()
  "Archive and reverse only the chosen messages, without a false success cue."
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (emacsvox-notmuch-test--insert-tag-tree)
    (let ((notmuch-archive-tags '("-inbox")) calls)
      (cl-letf (((symbol-function 'notmuch-tag)
                 (lambda (query &rest _) (push query calls))))
        (dolist (step '((notmuch-tree-archive-message nil "Archived message" "close-object")
                        (notmuch-tree-archive-message nil "Archive tags unchanged")
                        (notmuch-tree-archive-thread nil "Archived thread" "close-object")
                        (notmuch-tree-archive-thread nil "Archive tags unchanged")
                        (notmuch-tree-archive-thread (4) "Unarchived thread" "open-object")))
          (pcase-let* ((`(,command ,prefix ,text . ,cues) step)
                       (out (emacsvox-test--command-output command prefix)))
            (should (= 1 (length (nth 1 out))))
            (should (string-search text (car out)))
            (if cues
                (should (string-search (car cues) (car out)))
              (should-not (string-search "close-object" (car out))))
            (should (equal (notmuch-tree-thread-mapcar #'notmuch-tree-get-tags)
                           (cond (prefix '(("inbox") ("inbox")))
                                 ((eq command 'notmuch-tree-archive-message) '(nil ("inbox")))
                                 (t '(nil nil)))))))
        (let* ((notmuch-archive-tags nil)
               (out (emacsvox-test--command-output 'notmuch-tree-archive-message)))
          (should (string-search "Archive tags are not configured" (car out)))
          (should-not (string-search "close-object" (car out))))
        (should (= 5 (length calls)))
        (forward-line 2)
        (should (equal '("inbox") (notmuch-tree-get-tags)))))))

(ert-deftest emacsvox-notmuch-tree-archive-reads-the-destination-once ()
  "After archiving, identify the new row and keep its visible marks."
  (require 'emacsvox-test-speech)
  (dolist (case '(("a" "next" "Berry" "Archived message")
                  ("x" "next" "Berry" "Archived message")
                  ("A" "other" "Olive" "Archived thread")))
    (with-temp-buffer
      (emacsvox-notmuch-test--insert-tag-tree)
      (let ((notmuch-archive-tags '("-inbox")))
        (cl-letf (((symbol-function 'notmuch-tag) #'ignore))
          (pcase-let ((`(,key ,id ,author ,summary) case))
            (save-excursion
              (search-forward author)
              (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t))
            (let* ((out (emacsvox-test--command-output (key-binding key)))
                   (plans (nth 1 out))
                   (facts (and plans (emacsvox-aural-concrete-plan-facts (car plans)))))
              (should (equal id (notmuch-tree-get-message-id t)))
              (should (= 1 (length plans)))
              (should (eq (plist-get facts :mail-action-kind) 'archive))
              (should (eq (plist-get facts :mail-view-kind) 'tree))
              (should (string-search summary (car out)))
              (should (string-search "close-object" (car out)))
              (emacsvox-test--check-live-only out author))))))))

(ert-deftest emacsvox-notmuch-tree-archive-and-exit ()
  "Announce the archive and the protected buffer reached on exit."
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (with-temp-buffer
      (rename-buffer "Apricot destination" t)
      (switch-to-buffer (current-buffer))
      (emacsvox-speak--remember-name (propertize (buffer-name) 'secret t))
      (let ((destination (current-buffer)) (notmuch-archive-tags '("-inbox")))
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (emacsvox-notmuch-test--insert-tag-tree)
          (cl-letf (((symbol-function 'notmuch-tag) #'ignore))
            (let ((out (emacsvox-test--command-output (key-binding "X"))))
              (should (eq destination (current-buffer)))
              (dolist (text '("Archived thread" "close-object" "Apricot"))
                (should (= 2 (length (split-string (car out) text)))))
              (emacsvox-test--check-live-only out "Apricot"))))))))

(ert-deftest emacsvox-notmuch-tree-archive-waits-for-the-selected-thread ()
  "Combine a delayed destination with its result unless another key intervenes."
  (require 'emacsvox-test-speech)
  (dolist (cancel '(nil t))
    (save-window-excursion
      (with-temp-buffer
        (emacsvox-notmuch-test--insert-tag-tree)
        (let ((destination (current-buffer)) (notmuch-archive-tags '("-inbox")) results)
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (emacsvox-notmuch-test--insert-tag-tree)
            (forward-line 2)
            (cl-letf (((symbol-function 'notmuch-tag) #'ignore)
                      ((symbol-function 'notmuch-tree-next-thread-from-search)
                       (lambda (&optional _) (switch-to-buffer destination)))
                      ((symbol-function 'get-buffer-process) (lambda (_) 'current))
                      ((symbol-function 'process-status) (lambda (_) 'exit))
                      ((symbol-function 'process-exit-status) (lambda (_) 0))
                      ((symbol-function 'input-pending-p) #'ignore)
                      ((symbol-function 'emacsvox-aural-submit)
                       (lambda (text &rest _) (push text results))))
              (call-interactively (key-binding "A"))
              (should (eq destination (current-buffer)))
              (should-not results)
              (when cancel (run-hooks 'pre-command-hook))
              (emacsvox-notmuch--finish-tree-entry 'current)
              (emacsvox-notmuch--finish-tree-entry 'current)
              (should-not emacsvox-notmuch--tree-entry-function)
              (if cancel (should-not results)
                (should (= 1 (length results)))
                (should (string-match-p "Archived thread\nAmy Apple" (car results)))))))))))

(ert-deftest emacsvox-notmuch-tree-inherits-only-the-opening-search-result ()
  "Protect marked fields and the thread title before reading the first Tree row."
  (require 'emacsvox-test-speech)
  (require 'notmuch-tree)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (notmuch-search-mode)
      (let* ((inhibit-read-only t)
             (source (current-buffer))
             (notmuch-hl-line nil)
             (result '(:thread "fruit" :matched 2 :total 2 :date_relative "today"
                       :authors "Amy Apple, Ben Berry" :subject "Orchard Pears"
                       :tags ("garden" "inbox")))
             (emacsvox-notmuch-search-result-fields '(authors subject))
             (parser (generate-new-buffer " *tree-parser*"))
             tree process)
        (emacsvox-notmuch-test--insert-rendered-search-result (copy-tree result))
        (emacsvox-notmuch-test--insert-rendered-search-result
         (plist-put (copy-tree result) :thread "other"))
        (goto-char (point-min))
        (dolist (word '("Apple" "Pears" "garden"))
          (search-forward word (pos-eol))
          (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t))
        (beginning-of-line)
        (unwind-protect
            (cl-letf (((symbol-function 'notmuch-tree-worker)
                       (lambda (query &rest _)
                         (notmuch-tree-mode)
                         (setq-local notmuch-tree-basic-query query)
                         (setq-local notmuch-tree-target-msg "found")
                         (setq tree (current-buffer)
                               process (make-pipe-process :name "tree" :buffer tree :noquery t))
                         (process-put process 'parse-buf parser))))
              (call-interactively (key-binding (kbd "M-RET")))
              (with-current-buffer source (forward-line 1))
              (let* ((row '(:id "first" :match t :date_relative "today" :tags ("garden")
                            :headers (:From "Amy Apple <x@example.org>" :Subject "Orchard Pears")))
                     (reply '(:id "next" :match t :date_relative "today" :tags ("garden")
                              :headers (:From "Ben Berry <y@example.org>" :Subject "Re: Orchard Pears")))
                     (forest (list (list (list row (list (list reply)))))))
                (notmuch-tree-process-filter process (prin1-to-string forest)))
              (goto-char (point-min))
              (let ((out (emacsvox-test--command-output 'notmuch-tree-prev-message)))
                (should-not (string-search "Pears" (nth 2 out))))
              (dolist (word '("Apple" "Pears" "garden"))
                (search-forward word (pos-eol))
                (should (emacsvox-aural--marked-at-p (1- (point)))))
              (beginning-of-line)
              (let ((out (emacsvox-test--command-output 'notmuch-tree-next-message)))
                (emacsvox-test--check-live-only out "Apple")
                (should (string-search "Berry" (nth 2 out)))
                (should-not (string-search "Pears" (nth 3 out))))
              (let ((out (emacsvox-test--command-output 'notmuch-tree-prev-message)))
                (emacsvox-test--check-live-only out "Apple")
                (emacsvox-test--check-live-only out "Pears")))
          (when (process-live-p process) (delete-process process))
          (when (buffer-live-p tree) (kill-buffer tree))
          (when (buffer-live-p parser) (kill-buffer parser)))))))

(ert-deftest emacsvox-notmuch-tree-title-follows-a-direct-mark-across-refresh ()
  "Keep a newly marked subject out of the title, even before rows return."
  (with-temp-buffer
    (emacsvox-notmuch-test--insert-tag-tree)
    (rename-buffer "Re: Orchard Pears" t)
    (setq-local notmuch-tree-basic-query "thread:fruit")
    (search-forward "Pears" (pos-eol))
    (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
    (forward-line 1)
    (should-not (string-search "Pears" (emacsvox-aural--feedback-buffer-name)))
    (cl-letf (((symbol-function 'notmuch-tree-worker)
               (lambda (query &rest _)
                 (notmuch-tree-mode)
                 (setq-local notmuch-tree-basic-query query))))
      (notmuch-tree-refresh-view))
    (should (= 0 (buffer-size)))
    (should-not (string-search "Pears" (emacsvox-aural--feedback-buffer-name)))
    (rename-buffer "New Pears" t)
    (should (string-search "Pears" (emacsvox-aural--feedback-buffer-name)))))

(ert-deftest emacsvox-notmuch-tree-abbreviated-subjects-survive-layout-changes ()
  "Share a marked subject with its repeated replies, never another thread."
  (require 'emacsvox-test-speech)
  (require 'notmuch-tree)
  (dolist (flat '(nil t))
    (with-temp-buffer
      (let ((inhibit-read-only t)
            (emacsvox-notmuch-search-result-fields '(authors subject)))
        (cl-labels
            ((row (id)
               (list :id id :date_relative "today" :match t :tags '("inbox")
                     :headers (list :From (concat id " <x@example.org>")
                                    :Subject (if (equal id "Ben") "Re: Orchard Pears"
                                               "Orchard Pears"))))
             (render (list-view)
               (notmuch-tree-mode)
               (setq-local notmuch-tree-target-msg "found")
               (setq-local notmuch-tree-unthreaded list-view)
               (notmuch-tree-insert-forest
                (if list-view
                    (mapcar (lambda (name) (list (list (row name)))) '("Amy" "Ben" "Cara"))
                  (list (list (list (row "Amy") (list (list (row "Ben")))))
                        (list (list (row "Cara"))))))
               (goto-char (point-min))))
          (render flat)
          (when flat (forward-line))
          (search-forward "Pears" (pos-eol))
          (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
          (cl-letf (((symbol-function 'notmuch-tree-worker)
                     (lambda (&rest _) (render (not flat)))))
            (if flat (notmuch-tree-from-unthreaded-current-query)
              (notmuch-unthreaded-from-tree-current-query)))
          (if flat
              (progn
                (forward-line)
                (search-forward "..." (pos-eol))
                (should (emacsvox-aural--marked-string-p
                         (alist-get 'subject (emacsvox-notmuch--tree-marked-fields))))
                (emacsvox-test--check-live-only
                 (emacsvox-test--command-output 'notmuch-tree-prev-message) "Pears")
                (forward-line))
            (emacsvox-test--check-live-only
             (emacsvox-test--command-output 'notmuch-tree-next-message) "Pears"))
          (let ((out (emacsvox-test--command-output 'notmuch-tree-next-message)))
            (should (equal (notmuch-tree-get-message-id t) "Cara"))
            (should (string-search "Pears" (nth 2 out)))))))))

(ert-deftest emacsvox-notmuch-tree-unthreaded-navigation ()
  "The flat list uses actual status, sender and subject without tree levels."
  (require 'emacsvox-test-speech)
  (require 'notmuch-tree)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (notmuch-tree-mode)
      (setq-local notmuch-tree-unthreaded t)
      (let ((notmuch-tree-target-msg "found")
            (emacsvox-speak-messages nil)
            (emacsvox-notmuch-search-result-fields '(authors subject))
            (emacsvox-notmuch-search-status-icons
             '(("unread" . mail-unread) ("flagged" . mark-object))))
        (let ((inhibit-read-only t))
          (notmuch-tree-insert-forest
           '((((:id "a" :match t :date_relative "today"
                :headers (:From "Alice <a@example.org>" :Subject "Coffee"))))
             (((:id "b" :match t :date_relative "today" :tags ("unread" "flagged")
                :headers (:From "Ben <b@example.org>" :Subject "Lunch")))))))
        (goto-char (point-min))
        (dolist (step '(("n" "b" "Ben" "Lunch") ("P" "a" "Alice" "Coffee")
                        ("N" "b" "Ben" "Lunch") ("p" "a" "Alice" "Coffee")
                        ("<down>" "b" "Ben" "Lunch") ("<up>" "a" "Alice" "Coffee")))
          (pcase-let* ((`(,key ,id ,name ,subject) step)
                       (`(,wire ,plans ,history ,_)
                        (emacsvox-test--command-output (key-binding (kbd key))))
                       (facts (and plans (emacsvox-aural-concrete-plan-facts (car plans)))))
            (should (equal id (notmuch-tree-get-message-id t)))
            (should (= 1 (length plans)))
            (should (string-search (concat "q {" name " ") wire))
            (should (string-search (concat "q {" subject " ") wire))
            (should-not (string-match-p "^q .*\\(?:Tree\\|Level\\|replying to\\)" wire))
            (should (eq (equal id "b") (and (string-search "/mail-unread." wire) t)))
            (should (eq (equal id "b") (and (string-search "/mark-object." wire) t)))
            (should (equal '(focus-entered) (plist-get facts :events)))
            (should (eq (equal id "b") (and (memq 'flagged (plist-get facts :states)) t)))
            (should (eq 'unthreaded (plist-get facts :mail-view-kind)))
            (should (string-search ":mail-view-kind unthreaded" history))
            (should (string-search subject history))))
        (let* ((emacsvox-aural-session-rules
                '((:id flat-subject
                   :match (:role field :field-kind subject :mail-view-kind unthreaded)
                   :render (:content (:speak nil)))))
               (wire (car (emacsvox-test--command-output (key-binding "n")))))
          (should (string-search "q {Ben " wire))
          (should-not (string-search "Lunch" wire)))))))

(ert-deftest emacsvox-notmuch-tree-speaks-reply-relationships ()
  "Real Tree keys speak each selected row once, with its actual parent."
  (require 'notmuch-tree)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (notmuch-tree-mode)
      (let ((inhibit-read-only t)
            (notmuch-tree-target-msg "found")
            (emacsvox-notmuch-search-result-fields '(authors subject))
            spoken)
        (cl-labels ((msg (sender &optional nonmatch)
                      (list :id sender :match (not nonmatch) :date_relative "today"
                            :headers (list :From (format "%s <%s@example.org>" sender sender)
                                           :Subject "Lunch"))))
          ;; Two roots in one thread, followed by an independent thread.
          (notmuch-tree-insert-forest
           (list (list (list (msg "Alice")
                             (list (list (msg "Ben")
                                         (list (list (msg "Cara" t))))
                                   (list (msg "Dan"))))
                       (list (msg "Eve")))
                 (list (list (msg "Fred"))))))
        (goto-char (point-min))
        (cl-letf (((symbol-function 'emacsvox-aural-submit)
                   (lambda (text &rest _) (push (substring-no-properties text) spoken))))
          (dolist (step '(("n" "Ben" "Tree. Level 1. Ben, replying to Alice, expanded")
                          ("n" "Dan" "Dan, another reply to Alice")
                          ("P" "Cara" "Level 2. Cara, replying to Ben")
                          ("p" "Ben" "Level 1. Ben, replying to Alice, expanded")
                          ("P" "Alice" "Root. Alice, Lunch, expanded")
                          ("N" "Ben" "Level 1. Ben, replying to Alice, expanded")
                          ("N" "Cara" "Level 2. Cara, replying to Ben")
                          ("N" "Dan" "Level 1. Dan, another reply to Alice")
                          ("N" "Eve" "Eve, Lunch")
                          ("N" "Fred" "Fred, Lunch")))
            (setq spoken nil)
            (call-interactively (key-binding (car step)))
            (should (equal (notmuch-tree-get-message-id t) (nth 1 step)))
            (should (equal spoken (list (nth 2 step)))))
          (setq spoken nil)
          (notmuch-tree-prev-message)
          (should-not spoken)
          (let ((emacsvox-aural-submission-occasion 'navigation))
            (emacsvox-speak-line)
            (emacsvox-speak-visual-line)
            (should (equal spoken '("Eve, Lunch" "Eve, Lunch"))))
          (setq spoken nil)
          (let ((emacsvox-notmuch-search-result-fields '(subject)))
            (call-interactively (key-binding "P"))
            (should (equal spoken '("Tree. Level 1. Another reply"))))
          (goto-char (point-max))
          (insert "End of search results.\n")
          (forward-line -1)
          (setq spoken nil)
          (emacsvox-notmuch--tree-feedback)
          (should (equal spoken '("End of search results.")))
          (forward-line 1)
          (setq spoken nil)
          (emacsvox-notmuch--tree-feedback)
          (emacsvox-notmuch--tree-feedback)
          (should-not spoken))))))

(ert-deftest emacsvox-notmuch-tree-fold-speech-follows-visible-replies ()
  "TAB announces the actual branch visibility once, including partial folds."
  (require 'notmuch-tree)
  (require 'emacsvox-outline)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (notmuch-tree-mode)
      (let ((inhibit-read-only t)
            (notmuch-tree-target-msg "found")
            (notmuch-tree-outline-visibility nil)
            (emacsvox-notmuch-search-result-fields '(authors))
            submission-args spoken)
        (cl-labels ((msg (name &rest replies)
                      (list (list :id name :match t :date_relative "today"
                                  :headers (list :From name :Subject "Lunch"))
                            replies))
                    (visible (index)
                      (save-excursion
                        (goto-char (point-min))
                        (forward-line index)
                        (not (invisible-p (point)))))
                    (queued-cues (text occasion enabled)
                      (let* ((context (plist-put (emacsvox-aural-capture-context 'notmuch occasion)
                                                 :icons-enabled enabled))
                             (plans (emacsvox-aural--submission-plans-in
                                     (emacsvox-aural-prepare-text
                                      text (plist-get submission-args :facts) context
                                      (emacsvox-aural--source-compatibility-actions
                                       (plist-get submission-args :compatibility-actions)))))
                             queued)
                        (dolist (plan plans)
                          (dolist (action (emacsvox-aural-concrete-plan-before plan))
                            (cl-letf (((symbol-function 'emacsvox-queue-resource)
                                       (lambda (_)
                                         (push (list (if (eq plan (car plans)) 'first 'later)
                                                     (emacsvox-aural-concrete-action-cue action))
                                               queued))))
                              (emacsvox-aural-queue-concrete-action
                               action (emacsvox-aural-concrete-plan-context plan)))))
                        (nreverse queued)))
                    (press (key)
                      (setq spoken nil)
                      (call-interactively (key-binding (kbd key)))
                      (when (display-graphic-p) (redisplay t))
                      (nreverse spoken)))
          (notmuch-tree-insert-forest
           (list (list (msg "Alice" (msg "Ben" (msg "Cara")) (msg "Dan")))
                 (list (msg "Eve"))))
          (goto-char (point-min))
          (notmuch-tree-outline-mode 1)
          (cl-letf (((symbol-function 'emacsvox-aural-submit)
                     (lambda (text &rest args)
                       (setq submission-args args)
                       (push text spoken))))
            (let ((emacsvox-aural-session-rules
                   '((:id enter :match (:role tree-indicator :event tree-entered
                                       :mail-view-kind tree)
                          :render (:content (:speak nil)
                                   :before (:replace ((:id enter :kind cue :cue open-object))))))))
              (forward-line 4)
              (emacsvox-notmuch--tree-feedback)
              (should (equal (car spoken) "Eve"))
              (should-not (queued-cues (car spoken) 'navigation t))
              (goto-char (point-min))
              (emacsvox-notmuch--tree-feedback)
              (should (equal (queued-cues (car spoken) 'navigation t) '((first open-object)))))
            (dolist (step '(("collapsed" nil nil)
                            ("partially expanded" t nil)
                            ("expanded" t t)))
              (let ((result (press "TAB"))
                    (expected (unless (nth 2 step) '((first ellipses)))))
                (should (equal result (list (car step))))
                (should (equal (queued-cues (car result) 'state-change t) expected))
                (should-not (queued-cues (car result) 'state-change nil)))
              (should (eq (visible 1) (nth 1 step)))
              (should (eq (visible 2) (nth 2 step)))
              (should (visible 4))
              (setq spoken nil)
              (emacsvox-notmuch--tree-feedback)
              (should (string-suffix-p (concat "Alice, " (car step)) (car spoken)))
              (should (equal (queued-cues (car spoken) 'navigation t)
                             (unless (nth 2 step) '((first ellipses))))))
            (should (equal (press "M-TAB") '("Threads collapsed")))
            (should-not (visible 1))
            (emacsvox-notmuch--tree-feedback)
            (should (equal (car spoken) "Alice, collapsed"))
            (should (equal (press "M-TAB") '("All threads expanded")))
            (should (visible 2))
            (emacsvox-notmuch--tree-feedback)
            (should (equal (car spoken) "Alice, expanded"))
            (should (equal (press "M-TAB") '("All threads expanded")))
            (should (visible 2))
            (let* ((row (car (press "N")))
                   (facts (get-text-property 0 'emacsvox-aural-facts row))
                   (emacsvox-aural-session-rules
                    '((:id depth-tone :match (:role tree-indicator :event tree-level-changed)
                           :render (:content (:speak nil)
                                    :before (:append ((:id depth :kind tone :pitch 440
                                                          :duration 60)))))))
                   (prepared (emacsvox-aural-prepare-text
                              row (emacsvox-notmuch-message-facts
                                   (notmuch-tree-get-message-properties) 'focus-entered)
                              (emacsvox-aural-capture-context 'notmuch 'navigation)))
                   (plans (emacsvox-aural--submission-plans-in prepared)))
              (should (equal (plist-get facts :events) '(tree-level-changed)))
              (should (eq 1 (plist-get facts :tree-depth)))
              (should (eq 'tone (emacsvox-aural-concrete-action-kind
                                 (car (emacsvox-aural-concrete-plan-before (car plans))))))
              (should-not (emacsvox-aural-concrete-content-speak
                           (emacsvox-aural-concrete-plan-content (car plans))))
              (should (emacsvox-aural-concrete-content-speak
                       (emacsvox-aural-concrete-plan-content (cadr plans)))))
            (should (equal (press "N") '("Level 2. Cara, replying to Ben")))
            (should (equal (press "TAB") '("Nothing to fold here")))
            (should-not (queued-cues (car spoken) 'state-change t))))))))

(ert-deftest emacsvox-notmuch-tree-read-the-row-after-the-command-returns ()
  "Switch views and follow threads before Notmuch supplies the new rows."
  (require 'emacsvox-test-speech)
  (require 'notmuch-tree)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (notmuch-search-mode)
      (let ((inhibit-read-only t))
        (emacsvox-notmuch-test--insert-search-result "One" '(:thread "1" :subject "One"))
        (emacsvox-notmuch-test--insert-search-result "Two" '(:thread "2" :subject "Two")))
      (goto-char (point-min))
      (let (tree pending (process 'tree-process)
            (emacsvox-speak-messages nil) (notmuch-hl-line nil))
        (cl-letf (((symbol-function 'notmuch-tree-worker)
                   (lambda (query _context _target _open flat &rest _)
                     (notmuch-tree-mode)
                     (setq-local notmuch-tree-basic-query query)
                     (setq-local notmuch-tree-unthreaded flat)
                     (setq tree (current-buffer) pending t)))
                  ((symbol-function 'get-buffer-process)
                   (lambda (&optional buffer)
                     (and pending (eq (or buffer (current-buffer)) tree) process)))
                  ((symbol-function 'input-pending-p) #'ignore))
          (unwind-protect
              (dolist (step '(("M-RET" "1" "Alice") ("M-n" "2" "Ben")
                              ("M-p" "1" "Alice") ("U" "1" "Alice" t)
                              ("Z" "1" "Alice") ("U" "1" nil t)))
                (pcase-let* ((`(,key ,id ,sender . ,flat) step)
                             (command (key-binding (kbd key)))
                             (`(,wire ,plans ,history ,_)
                              (emacsvox-test--command-output
                               (lambda ()
                                 (interactive)
                                 (call-interactively command)
                                 (setq pending nil)
                                 (should (eq tree (current-buffer)))
                                 (should (equal notmuch-tree-basic-query (concat "thread:" id)))
                                 (should (eq notmuch-tree-unthreaded (car flat)))
                                 (let ((inhibit-read-only t)
                                       (msg (list :id id :match t :date_relative "today"
                                                  :headers (list :From sender :Subject "Coffee"))))
                                   (when sender
                                     (notmuch-tree-insert-forest (list (list (list msg)))))
                                   (goto-char (point-max))
                                   (insert "End of search results.\n")
                                   (goto-char (point-min)))
                                 (let ((status (symbol-function 'process-status))
                                       (exit (symbol-function 'process-exit-status)))
                                   (cl-letf (((symbol-function 'process-status)
                                              (lambda (p) (if (eq p process) 'exit (funcall status p))))
                                             ((symbol-function 'process-exit-status)
                                              (lambda (p) (if (eq p process) 0 (funcall exit p)))))
                                     (run-hook-with-args 'notmuch-tree-process-exit-functions
                                                         process)))))))
                  (should (= 1 (length plans)))
                  (should (string-search (or sender "No search results") wire))
                  (should (string-search (or sender "No search results") history))
                  (if sender
                      (should (string-search "Coffee" wire))
                    (should (string-search "/warn-user." wire)))))
            (setq pending nil)
            (when (buffer-live-p tree)
              (kill-buffer tree))))))))

(ert-deftest emacsvox-notmuch-tree-entry-reads-only-the-untouched-selected-tree ()
  "A delayed Tree entry belongs to its own process and the selected buffer."
  (require 'notmuch-tree)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (notmuch-tree-mode)
      (let ((buffer (current-buffer)) (presentations 0))
        (cl-letf (((symbol-function 'get-buffer-process) (lambda (_) 'current))
                  ((symbol-function 'process-status) (lambda (_) 'exit))
                  ((symbol-function 'process-exit-status) (lambda (_) 0))
                  ((symbol-function 'input-pending-p) #'ignore)
                  ((symbol-function 'notmuch-tree-get-message-properties)
                   (lambda () '(:id "selected")))
                  ((symbol-function 'emacsvox-notmuch--tree-feedback)
                   (lambda () (cl-incf presentations))))
          (emacsvox-notmuch--tree-entry)
          (emacsvox-notmuch--finish-tree-entry 'older)
          (should (eq emacsvox-notmuch--tree-entry-process 'current))
          (run-hooks 'pre-command-hook)
          (emacsvox-notmuch--finish-tree-entry 'current)
          (should (zerop presentations))
          (emacsvox-notmuch--tree-entry)
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (with-current-buffer buffer (emacsvox-notmuch--finish-tree-entry 'current)))
          (should (zerop presentations))
          (switch-to-buffer buffer)
          (emacsvox-notmuch--tree-entry)
          (emacsvox-notmuch--finish-tree-entry 'current)
          (emacsvox-notmuch--finish-tree-entry 'current)
          (should (= presentations 1)))))))

(ert-deftest emacsvox-notmuch-tree-explicit-open-announces-message-once ()
  "Explicit split and full-window opens speak once. Automatic previews stay quiet."
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (notmuch-tree-mode)
      (let* ((tree (current-buffer))
             (notmuch-show-mark-read-tags nil)
             (emacsvox-notmuch-show-message-fields '(subject))
             (msg '(:id "reply" :match t :tags ("inbox") :date_relative "today"
                    :headers (:From "Reader" :Subject "Reply")
                    :body ((:id 1 :content-type "text/plain" :content "Reply body."))))
             show spoken views)
        (let ((inhibit-read-only t)) (insert (propertize "Reply\n" :notmuch-message-properties msg)))
        (goto-char (point-min))
        (unwind-protect
            (cl-letf (((symbol-function 'notmuch--run-show) (lambda (&rest _) (copy-tree msg)))
                      ((symbol-function 'notmuch-tree-show-out) #'ignore)
                      ((symbol-function 'emacsvox-aural-submit)
                       (lambda (text &rest args)
                         (push (plist-get (plist-get args :facts) :mail-view-kind) views)
                         (push text spoken))))
              (setq show (notmuch-tree-show-message nil))
              (should (buffer-live-p show))
              (should-not spoken)
              (call-interactively (key-binding (kbd "RET")))
              (should (eq tree (current-buffer)))
              (should (equal spoken '("Reply\nReply body.")))
              (should (equal views '(tree)))
              (setq spoken nil)
              (let ((current-prefix-arg '(4))) (call-interactively (key-binding (kbd "RET"))))
              (setq show (current-buffer))
              (should (eq major-mode 'notmuch-show-mode))
              (should (equal views '(nil tree)))
              (should (equal spoken '("Reply\nReply body."))))
          (when (and (buffer-live-p show) (not (eq show tree))) (kill-buffer show)))))))

(ert-deftest emacsvox-notmuch-show-reverses-across-closed-replies ()
  "Both directions keep the spoken message selected across closed replies."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (notmuch-show-mode)
      (dolist (id '("first" "second" "third" "fourth" "fifth"))
        (emacsvox-notmuch-test--insert-quote-mail
         id (list (list :id 1 :content-type "text/plain" :content (concat "Body " id))))
        (notmuch-show-message-visible
         (notmuch-show-get-message-properties) (member id '("second" "fourth"))))
      (goto-char (point-min))
      (let ((emacsvox-notmuch-show-message-fields '(subject)) spoken)
        (cl-letf (((symbol-function 'emacsvox-aural-submit)
                   (lambda (text &rest _) (setq spoken (substring-no-properties text)))))
          (dolist (step '(("n" "second") ("n" "fourth")
                          ("P" "third") ("N" "fourth")
                          ("n" "fourth" "End of thread")
                          ("p" "second") ("p" "second" "Beginning of thread")
                          ("N" "third") ("P" "second")
                          ("P" "first") ("n" "second")
                          ("n" "fourth") ("N" "fifth") ("p" "fourth")))
            (pcase-let ((`(,key ,id . ,boundary) step))
              (setq spoken nil)
              (call-interactively (key-binding key))
              (should (equal (notmuch-show-get-message-id t) id))
              (should-not (invisible-p (point)))
              (if boundary
                  (should (equal spoken (car boundary)))
                (should (string-match-p (regexp-quote id) spoken))
                (unless (notmuch-show-message-visible-p)
                  (should (= (point) (car (notmuch-show-message-extent))))
                  (should-not (string-match-p "\n" spoken)))))))))))

(ert-deftest emacsvox-notmuch-show-speaker-is-quiet-outside-show-mode ()
  "Show navigation that moves to another view does not read stale data."
  (with-temp-buffer
    (let (called)
      (cl-letf (((symbol-function 'notmuch-show-get-message-properties)
                 (lambda () (setq called t))))
        (should-not (emacsvox-notmuch-speak-show-message)))
      (should-not called))))

(ert-deftest emacsvox-notmuch-show-advance-speaks-message-transition ()
  "Space speaks a semantic summary when it advances to another message."
  (with-temp-buffer
    (setq major-mode 'notmuch-show-mode)
    (let ((ems--interactive-fn-name 'notmuch-show-advance)
          (message-ids '("first" "second"))
          (calls 0)
          events)
      (cl-letf
          (((symbol-function 'emacsvox-notmuch--current-show-message-id)
            (lambda () (pop message-ids)))
           ((symbol-function 'emacsvox-notmuch--show-navigation-feedback)
            (lambda () (push 'message events))))
        (should
         (eq
          (emacsvox--advice-notmuch-show-advance-around
           (lambda ()
             (cl-incf calls)
             'advanced))
          'advanced)))
      (should (= calls 1))
      (should (equal events '(message))))))

(ert-deftest emacsvox-notmuch-show-advance-speaks-window-after-scroll ()
  "Space speaks the visible window when it scrolls within one message."
  (let* ((probe
          (emacsvox-notmuch-test--displayed-scroll-feedback
           'notmuch-show-advance
           #'emacsvox--advice-notmuch-show-advance-around))
         (captured (plist-get probe :captured)))
    (should (eq (plist-get probe :result) 'scrolled))
    (should (= (plist-get probe :calls) 1))
    (should
     (= (plist-get probe :visible-start)
        (plist-get probe :scroll-start)))
    (should
     (string-prefix-p "visible 31\n" (plist-get probe :expected)))
    (should
     (equal
      (substring-no-properties (car captured))
      (plist-get probe :expected)))
    (should (eq (nth 2 captured) 'navigation))
    (should
     (equal
      (mapcar
       #'emacsvox-aural-compatibility-action-value
       (nth 3 captured))
      '(scroll)))))

(ert-deftest emacsvox-notmuch-show-advance-announces-thread-end ()
  "Space submits one semantic boundary when it cannot advance."
  (with-temp-buffer
    (setq major-mode 'notmuch-show-mode)
    (insert "message body")
    (goto-char (point-max))
    (let ((ems--interactive-fn-name 'notmuch-show-advance)
          (calls 0)
          feedback)
      (cl-letf
          (((symbol-function 'emacsvox-notmuch--current-show-message-id)
            (lambda () "same"))
           ((symbol-function 'emacsvox-notmuch--submit-text-feedback)
            (lambda (&rest arguments)
              (setq feedback arguments)
              'submission)))
        (should
         (eq
          (emacsvox--advice-notmuch-show-advance-around
           (lambda ()
             (cl-incf calls)
             'at-end))
          'at-end)))
      (should (= calls 1))
      (should
       (equal
        feedback
        '((:role message-thread :mail-action-kind select
           :events (focus-entered))
          navigation select-object "End of thread"))))))

(ert-deftest emacsvox-notmuch-show-rewind-is-target-aware ()
  "Programmatic rewind remains quiet and preserves its return value."
  (with-temp-buffer
    (setq major-mode 'notmuch-show-mode)
    (let ((calls 0)
          events)
      (cl-letf
          (((symbol-function 'emacsvox-notmuch--current-show-message-id)
            (lambda () "same"))
           ((symbol-function 'emacsvox-icon)
            (lambda (icon) (push icon events))))
        (should
         (eq
          (emacsvox--advice-notmuch-show-rewind-around
           (lambda ()
             (cl-incf calls)
             'rewound))
          'rewound)))
      (should (= calls 1))
      (should-not events))))

(ert-deftest emacsvox-notmuch-space-uses-state-aware-reading ()
  "The command actually bound to Space uses state-aware page feedback."
  (let* ((probe
          (emacsvox-notmuch-test--displayed-scroll-feedback
           'notmuch-show-advance-and-archive
           #'emacsvox--advice-notmuch-show-advance-and-archive-around))
         (captured (plist-get probe :captured)))
    (should (eq (plist-get probe :result) 'scrolled))
    (should (= (plist-get probe :calls) 1))
    (should
     (= (plist-get probe :visible-start)
        (plist-get probe :scroll-start)))
    (should
     (string-prefix-p "visible 31\n" (plist-get probe :expected)))
    (should
     (equal
      (substring-no-properties (car captured))
      (plist-get probe :expected)))
    (should (eq (nth 2 captured) 'navigation))
    (should
     (equal
      (mapcar
       #'emacsvox-aural-compatibility-action-value
       (nth 3 captured))
      '(scroll)))))

(ert-deftest emacsvox-notmuch-space-delegates-end-of-thread-archive-state ()
  "Space delegates its end-of-thread operation to the archive owner."
  (with-temp-buffer
    (setq major-mode 'notmuch-show-mode)
    (let ((ems--interactive-fn-name 'notmuch-show-advance-and-archive)
          (calls 0)
          lifecycle)
      (cl-letf
          (((symbol-function 'emacsvox-notmuch--archive-state-around)
            (lambda (target object original arguments all-show observe-state)
              (setq lifecycle
                    (list target object arguments all-show observe-state))
              (apply original arguments))))
        (should
         (eq
          (emacsvox--advice-notmuch-show-advance-and-archive-around
           (lambda ()
             (cl-incf calls)
             'archived))
          'archived)))
      (should (= calls 1))
      (should
       (equal
        lifecycle
        '(notmuch-show-advance-and-archive thread nil t nil))))))

(ert-deftest emacsvox-notmuch-show-opening-message-cues-and-speaks ()
  "Opening a message body plays an opening cue and identifies it."
  (let ((ems--interactive-fn-name 'notmuch-show-toggle-message)
        captured)
    (cl-letf
        (((symbol-function 'notmuch-show-get-message-properties)
          (lambda () '(:message-visible t)))
         ((symbol-function 'emacsvox-notmuch--submit-show-message)
          (lambda (&rest arguments) (setq captured arguments))))
      (emacsvox--advice-notmuch-show-toggle-message-after))
    (should (equal (car captured) '(:message-visible t)))
    (should
     (equal
      (plist-get (nth 2 captured) :events)
      '(visibility-changed)))
    (should (eq (nth 3 captured) 'state-change))
    (should (eq (nth 4 captured) 'open-object))))

(ert-deftest emacsvox-notmuch-show-closing-message-uses-icon-only ()
  "Closing a message body uses a concise nonverbal cue."
  (let ((ems--interactive-fn-name 'notmuch-show-toggle-message)
        captured)
    (cl-letf
        (((symbol-function 'notmuch-show-get-message-properties)
          (lambda () '(:message-visible nil)))
         ((symbol-function 'emacsvox-notmuch--submit-text-feedback)
          (lambda (&rest arguments) (setq captured arguments))))
      (emacsvox--advice-notmuch-show-toggle-message-after))
    (should
     (equal
      (plist-get (car captured) :events)
      '(visibility-changed)))
    (should (eq (nth 1 captured) 'state-change))
    (should (eq (nth 2 captured) 'close-object))
    (should-not (nth 3 captured))))

(ert-deftest emacsvox-notmuch-show-open-all-feedback-is-target-aware ()
  "The all-message owner suppresses nested single-message feedback."
  (let ((ems--interactive-fn-name 'notmuch-show-open-or-close-all)
        captured)
    (cl-letf
        (((symbol-function 'notmuch-show-mapc)
          (lambda (function)
            (funcall function)
            (funcall function)))
         ((symbol-function 'notmuch-show-get-message-properties)
          (lambda () '(:message-visible t)))
         ((symbol-function 'emacsvox-notmuch--submit-text-feedback)
          (lambda (&rest arguments) (setq captured arguments))))
      (emacsvox--advice-notmuch-show-toggle-message-after)
      (emacsvox--advice-notmuch-show-open-or-close-all-after))
    (should
     (equal
      captured
      '((:role message-thread :mail-action-kind show :visibility expanded)
        state-change open-object "Opened all 2 messages")))))

(ert-deftest emacsvox-notmuch-show-open-or-close-all-reports-thread-state ()
  "Public all-message visibility commands report one resulting thread state."
  (with-temp-buffer
    (setq major-mode 'notmuch-show-mode)
    (emacsvox-notmuch-test--insert-rendered-show-message "one" t)
    (let ((second
           (emacsvox-notmuch-test--insert-rendered-show-message "two" nil)))
      (emacsvox-notmuch-test--insert-rendered-show-message "three" t)
      (goto-char second)
      (let ((initial-point (point))
            submissions)
        (cl-letf
            (((symbol-function 'emacsvox-aural-submit)
              (lambda (content &rest arguments)
                (push (cons content arguments) submissions)
                'submission)))
          (funcall-interactively #'notmuch-show-open-or-close-all)
          (should (= (point) initial-point))
          (should
           (equal
            (emacsvox-notmuch-test--show-visibilities)
            '(t t t)))
          (should (= (length submissions) 1))
          (pcase-let ((`(,content . ,arguments) (car submissions)))
            (should (equal content "Opened all 3 messages"))
            (should
             (equal
              (plist-get arguments :facts)
              '(:role message-thread :mail-action-kind show
                :visibility expanded)))
            (should
             (equal
              (mapcar
               #'emacsvox-aural-compatibility-action-value
               (plist-get arguments :compatibility-actions))
              '(open-object))))
          (setq submissions nil)
          (let ((current-prefix-arg '(4)))
            (funcall-interactively #'notmuch-show-open-or-close-all))
          (should (= (point) initial-point))
          (should
           (equal
            (emacsvox-notmuch-test--show-visibilities)
            '(nil nil nil)))
          (should (= (length submissions) 1))
          (pcase-let ((`(,content . ,arguments) (car submissions)))
            (should (equal content "Closed all 3 messages"))
            (should
             (equal
              (plist-get arguments :facts)
              '(:role message-thread :mail-action-kind hide
                :visibility folded)))
            (should
             (equal
              (mapcar
               #'emacsvox-aural-compatibility-action-value
               (plist-get arguments :compatibility-actions))
              '(close-object))))
          (setq submissions nil)
          (notmuch-show-open-or-close-all)
          (should (= (point) initial-point))
          (should
           (equal
            (emacsvox-notmuch-test--show-visibilities)
            '(t t t)))
          (should-not submissions))))))

(ert-deftest emacsvox-notmuch-show-all-visibility-mismatch-is-not-success ()
  "A mixed post-state never produces a false all-messages confirmation."
  (let (captured)
    (cl-letf
        (((symbol-function 'emacsvox-notmuch--show-thread-visibility-state)
          (lambda () '(:count 3 :visible 2)))
         ((symbol-function 'emacsvox-notmuch--submit-text-feedback)
          (lambda (&rest arguments) (setq captured arguments))))
      (emacsvox-notmuch--show-all-visibility-feedback t))
    (should
     (equal
      captured
      '((:role message-thread :mail-action-kind show
         :events (operation-failed))
        state-change warn-user
        "Message visibility incomplete: 2 of 3 messages open")))))

(ert-deftest emacsvox-notmuch-describes-tag-changes ()
  "Tag-change summaries distinguish additions and removals."
  (should
   (equal
    (emacsvox-notmuch--tag-change-summary
     '("+work" "+urgent" "-inbox"))
    "Added work, urgent; Removed inbox")))

(ert-deftest emacsvox-notmuch-tag-removal-keeps-protection-from-the-old-row ()
  "Keep the visible name in the live confirmation only, even after removal."
  (require 'emacsvox-test-speech)
  (dolist (view '(search show))
    (ert-info ((symbol-name view))
      (with-temp-buffer
        (let ((inhibit-read-only t)
              (emacsvox-notmuch-show-message-fields '(subject))
              (emacsvox-notmuch-search-result-fields '(subject))
              (tags '("agarden" "garden" "inbox" "summer")))
          (if (eq view 'search)
              (let ((row (copy-tree emacsvox-notmuch-test--search-result)))
                (notmuch-search-mode)
                (setf (plist-get row :thread) "one" (plist-get row :total) 1
                      (plist-get row :tags) tags (plist-get row :orig-tags) tags)
                (emacsvox-notmuch-test--insert-rendered-search-result row))
            (notmuch-show-mode)
            (notmuch-show-insert-msg
             (list :id "one" :match t :tags tags :date_relative "today"
                   :headers '(:From "Clare Olive <sender@example.invalid>" :Subject "Topic")
                   :body '((:id 1 :content-type "text/plain" :content "Meeting"))) 1))
          (goto-char (point-min))
          (search-forward "garden" nil nil 2)
          (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
          (cl-letf (((symbol-function 'notmuch-read-tag-changes)
                     (lambda (&rest _) '("-garden" "-summer")))
                    ((symbol-function 'notmuch-tag) #'ignore)
                    ((symbol-function 'notmuch-search-find-stable-query-region)
                     (lambda (&rest _) "thread:one")))
            (let ((out (emacsvox-test--command-output
                        (if (eq view 'search) 'notmuch-search-remove-tag 'notmuch-show-remove-tag))))
              (should (string-search "Removed" (car out)))
              (emacsvox-test--check-live-only out "garden")
              (should (string-search "summer" (nth 2 out)))
              (should (equal '("agarden" "inbox") (emacsvox-notmuch--current-tags)))
              (should-not (text-properties-at 0 (cadr tags))))))))))

(ert-deftest emacsvox-notmuch-tag-removal-respects-marks-on-later-rows ()
  "Combining the same change across threads preserves the second row's mark."
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (notmuch-search-mode)
    (let ((inhibit-read-only t))
      (dolist (id '("one" "two"))
        (let ((row (copy-tree emacsvox-notmuch-test--search-result)))
          (setf (plist-get row :thread) id (plist-get row :query) (list (concat "thread:" id) nil)
                (plist-get row :matched) 1 (plist-get row :total) 1
                (plist-get row :tags) '("garden") (plist-get row :orig-tags) '("garden"))
          (emacsvox-notmuch-test--insert-rendered-search-result row)))
      (goto-char (point-min))
      (search-forward "garden" nil nil 2)
      (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t)
      (goto-char (point-min))
      (cl-letf (((symbol-function 'notmuch-read-tag-changes) (lambda (&rest _) '("-garden")))
                ((symbol-function 'notmuch-tag) #'ignore))
        (let ((out (emacsvox-test--command-output 'notmuch-search-tag-all)))
          (should (string-search "2 threads targeted" (car out)))
          (emacsvox-test--check-live-only out "garden")
          (should (= 1 (length (nth 1 out)))))))))

(ert-deftest emacsvox-notmuch-search-tag-reports-actual-change-once ()
  "A public interactive Search tag wrapper reports its actual delta once."
  (with-temp-buffer
    (setq major-mode 'notmuch-search-mode)
    (let* ((result (copy-tree emacsvox-notmuch-test--search-result))
           (ems--interactive-fn-name 'notmuch-search-add-tag)
           backend-calls
           events)
      (setf (plist-get result :thread) "thread:one"
            (plist-get result :tags) '("inbox")
            (plist-get result :orig-tags) '("inbox"))
      (let ((start
             (emacsvox-notmuch-test--insert-rendered-search-result result)))
        (goto-char start)
        (let ((initial-point (point)))
          (cl-letf
              (((symbol-function 'notmuch-search-find-stable-query-region)
                (lambda (&rest _) "thread:one"))
               ((symbol-function 'notmuch-tag)
                (lambda (&rest arguments)
                  (push arguments backend-calls)))
               ((symbol-function 'emacsvox-aural-submit)
                (emacsvox-test--notmuch-submission-recorder
                 (lambda (event) (push event events)))))
            (should-not
             (notmuch-search-add-tag
              '("+work" "-inbox") start start)))
          (should (= (point) initial-point))
          (should
           (equal (plist-get (notmuch-search-get-result) :tags) '("work")))
          (should (= (length backend-calls) 1))
          (setq events (nreverse events))
          (should (equal (car events) '(icon task-done)))
          (should (= (length events) 2))
          (should
           (string-prefix-p
            "Added work; Removed inbox\nAlice Smith"
            (cadr (cadr events)))))))))

(ert-deftest emacsvox-notmuch-search-tag-no-ops-are-explicit ()
  "Adding an existing or removing an absent Search tag says it is unchanged."
  (dolist
      (case
       '((notmuch-search-add-tag "+work")
         (notmuch-search-remove-tag "-absent")))
    (with-temp-buffer
      (setq major-mode 'notmuch-search-mode)
      (let* ((target (car case))
             (change (cadr case))
             (result (copy-tree emacsvox-notmuch-test--search-result))
             (ems--interactive-fn-name target)
             backend-calls
             submissions)
        (setf (plist-get result :thread) "thread:one"
              (plist-get result :total) 1
              (plist-get result :matched) 1
              (plist-get result :tags) '("work")
              (plist-get result :orig-tags) '("work"))
        (let ((start
               (emacsvox-notmuch-test--insert-rendered-search-result result)))
          (goto-char start)
          (let ((initial-point (point)))
            (cl-letf
                (((symbol-function 'notmuch-search-find-stable-query-region)
                  (lambda (&rest _) "thread:one"))
                 ((symbol-function 'notmuch-tag)
                  (lambda (&rest arguments)
                    (push arguments backend-calls)))
                 ((symbol-function 'emacsvox-aural-submit)
                  (lambda (content &rest arguments)
                    (push
                     (cons (substring-no-properties content) arguments)
                     submissions))))
              (should-not (funcall target (list change) start start)))
            (should (= (point) initial-point))
            (should
             (equal
              (plist-get (notmuch-search-get-result) :tags)
              '("work")))
            (should (= (length backend-calls) 1))
            (should (= (length submissions) 1))
            (pcase-let* ((`(,content . ,arguments) (car submissions))
                         (facts (plist-get arguments :facts)))
              (should (equal content "Tags unchanged"))
              (should
               (equal facts '(:role message :mail-action-kind tag :mail-threads-targeted 1)))
              (should-not (plist-get facts :events))
              (should-not
               (plist-get arguments :compatibility-actions)))))))))

(ert-deftest emacsvox-notmuch-search-tag-comparison-follows-the-selected-thread ()
  "Compare one selected row directly and recover its identity after a reorder."
  (with-temp-buffer
    (setq major-mode 'notmuch-search-mode)
    (let* ((one '(:thread "one" :tags nil))
           (two (list :thread "two" :tags '("work")))
           (three '(:thread "three" :tags nil))
           (_ (emacsvox-notmuch-test--insert-search-result "First" one))
           (start (emacsvox-notmuch-test--insert-search-result "Second" two))
           (snapshot (emacsvox-notmuch--capture-tag-snapshot
                      'notmuch-search-tag (list '("+done") start start)))
           (get-result (symbol-function 'notmuch-search-get-result))
           visited)
      (emacsvox-notmuch-test--insert-search-result "Third" three)
      (setf (plist-get two :tags) '("done" "work"))
      (cl-letf (((symbol-function 'notmuch-search-get-result)
                 (lambda (&optional pos)
                   (let ((row (funcall get-result pos)))
                     (push (plist-get row :thread) visited)
                     row))))
        (should (equal (plist-get (emacsvox-notmuch--tag-snapshot-result snapshot) :changes)
                       '("+done")))
        (should (equal (delete-dups visited) '("two"))))
      (put-text-property start (+ start (length "Second\n")) 'notmuch-search-result three)
      (put-text-property (+ start (length "Second\n")) (point-max) 'notmuch-search-result two)
      (should (equal (plist-get (emacsvox-notmuch--tag-snapshot-result snapshot) :changes)
                     '("+done"))))))

(ert-deftest emacsvox-notmuch-search-tag-union-cannot-prove-message-changes ()
  "A multi-message thread can already display a tag held by one message."
  (dolist (case '((notmuch-search-add-tag "+work" "Tag changes applied")
                  (notmuch-search-tag-all "-work" "Tag changes applied. 1 thread targeted")
                  (notmuch-search-remove-tag "-absent" "Tags unchanged")))
    (with-temp-buffer
      (setq major-mode 'notmuch-search-mode)
      (let ((result (copy-tree emacsvox-notmuch-test--search-result))
            (target (car case)) spoken)
        (setf (plist-get result :thread) "mixed"
              (plist-get result :matched) 1
              (plist-get result :total) 2)
        (emacsvox-notmuch-test--insert-rendered-search-result result)
        (goto-char (point-min))
        (cl-letf (((symbol-function 'notmuch-search-find-stable-query-region)
                   (lambda (&rest _) "thread:mixed"))
                  ((symbol-function 'notmuch-tag) #'ignore)
                  ((symbol-function 'emacsvox-aural-submit)
                   (lambda (text &rest _) (push text spoken))))
          (funcall-interactively target (list (cadr case))))
        (should (equal spoken (list (nth 2 case))))))))

(ert-deftest emacsvox-notmuch-target-count-respects-status-map ()
  "A group reports its size without reading status tags or playing muted cues."
  (dolist (icon '(nil mark-object))
    (with-temp-buffer
      (notmuch-search-mode)
      (let ((inhibit-read-only t)
            (emacsvox-notmuch-search-status-icons (list (cons "review" icon)))
            (entry (copy-tree emacsvox-notmuch-test--search-result))
            events)
        (setf (plist-get entry :thread) "one"
              (plist-get entry :query) '("thread:one" nil)
              (plist-get entry :matched) 1
              (plist-get entry :total) 1)
        (emacsvox-notmuch-test--insert-rendered-search-result entry)
        (goto-char (point-min))
        (cl-letf (((symbol-function 'notmuch-tag) #'ignore)
                  ((symbol-function 'emacsvox-aural-submit)
                   (emacsvox-test--notmuch-submission-recorder
                    (lambda (event) (push event events)))))
          (dolist (case '(("+review" mark-object) ("-review" deselect-object)))
            (setq events nil)
            (funcall-interactively #'notmuch-search-tag-all (list (car case)))
            (should
             (equal (nreverse events)
                    (append (when icon (list (list 'icon (cadr case))))
                            '((speak "Tag changes applied. 1 thread targeted"))))))
          (setq events nil)
          (funcall-interactively #'notmuch-search-tag-all '("+review" "+blue"))
          (should
           (equal (nreverse events)
                  (append '((icon task-done))
                          (when icon '((icon mark-object)))
                          '((speak "Added blue. 1 thread targeted"))))))))))

(ert-deftest emacsvox-notmuch-target-count-excludes-next-row ()
  "A selection ending at the next thread names neither its sender nor its state."
  (with-temp-buffer
    (notmuch-search-mode)
    (let ((inhibit-read-only t)
          (emacsvox-use-icons t)
          (emacsvox-aural-user-rules
           '((:id quiet-pair
              :match (:module notmuch :mail-threads-targeted 2 :legacy-cue task-done)
              :render (:before (:remove (legacy-cue))))))
          queries starts speech)
      (dolist (id '("one" "two" "three"))
        (let ((entry (copy-tree emacsvox-notmuch-test--search-result)))
          (setf (plist-get entry :thread) id
                (plist-get entry :query) (list (concat "thread:" id) nil)
                (plist-get entry :subject) id
                (plist-get entry :matched) 1
                (plist-get entry :total) 1)
          (push (emacsvox-notmuch-test--insert-rendered-search-result entry) starts)))
      (goto-char (car starts))
      (cl-letf (((symbol-function 'notmuch-tag)
                 (lambda (query _changes &rest _) (push query queries)))
                ((symbol-function 'tts-speak)
                 (lambda (prepared) (push prepared speech))))
        (funcall-interactively #'notmuch-search-add-tag '("+review") (point-min) (point))
        (should (= (length queries) 1))
        (should (string-match-p "thread:one" (car queries)))
        (should (string-match-p "thread:two" (car queries)))
        (should-not (string-match-p "thread:three" (car queries)))
        (should (= (length speech) 1))
        (should (equal (car speech) "Added review. 2 threads targeted"))
        (let* ((plan (emacsvox-aural-concrete-plan-at 0 (pop speech)))
               (facts (emacsvox-aural-concrete-plan-facts plan)))
          (should (eq (plist-get facts :role) 'message-thread))
          (should (equal (plist-get facts :events) '(message-marked)))
          (should (eq (plist-get facts :mail-action-kind) 'tag))
          (should (= (plist-get facts :mail-threads-targeted) 2))
          (should-not (plist-get facts :states))
          (should-not (emacsvox-aural-concrete-plan-before plan)))
        (should (equal (plist-get (notmuch-search-get-result) :thread) "three"))
        (funcall-interactively #'notmuch-search-add-tag '("+review") (point) (point))
        (should (= (length speech) 1))
        (let* ((plan (emacsvox-aural-concrete-plan-at 0 (car speech)))
               (facts (emacsvox-aural-concrete-plan-facts plan)))
          (should (= (plist-get facts :mail-threads-targeted) 1))
          (should (memq 'task-done
                        (mapcar #'emacsvox-aural-concrete-action-cue
                                (emacsvox-aural-concrete-plan-before plan)))))))))

(ert-deftest emacsvox-notmuch-search-region-reports-only-actual-tag-delta ()
  "A mixed Search region reports tags changed on at least one target."
  (with-temp-buffer
    (setq major-mode 'notmuch-search-mode)
    (let* ((first (copy-tree emacsvox-notmuch-test--search-result))
           (second (copy-tree emacsvox-notmuch-test--search-result))
           (ems--interactive-fn-name 'notmuch-search-add-tag)
           backend-calls
           events)
      (setf (plist-get first :thread) "thread:one"
            (plist-get first :tags) '("work")
            (plist-get first :orig-tags) '("work")
            (plist-get second :thread) "thread:two"
            (plist-get second :authors) "Bob Jones"
            (plist-get second :subject) "Second result"
            (plist-get second :tags) '("inbox")
            (plist-get second :orig-tags) '("inbox"))
      (let ((first-start
             (emacsvox-notmuch-test--insert-rendered-search-result first))
            (second-start
             (emacsvox-notmuch-test--insert-rendered-search-result second)))
        (goto-char second-start)
        (cl-letf
            (((symbol-function 'notmuch-search-find-stable-query-region)
              (lambda (&rest _) "thread:one or thread:two"))
             ((symbol-function 'notmuch-tag)
              (lambda (&rest arguments)
                (push arguments backend-calls)))
             ((symbol-function 'emacsvox-aural-submit)
              (emacsvox-test--notmuch-submission-recorder
               (lambda (event) (push event events)))))
          (should-not
           (notmuch-search-add-tag '("+work") first-start (point-max))))
        (should (= (length backend-calls) 1))
        (should
         (member
          "work"
          (plist-get (notmuch-search-get-result first-start) :tags)))
        (should
         (member
          "work"
          (plist-get (notmuch-search-get-result second-start) :tags)))
        (setq events (nreverse events))
        (should (equal (car events) '(icon task-done)))
        (should (= (length events) 2))
        (should (equal (cadr events) '(speak "Added work. 2 threads targeted")))))))

(ert-deftest emacsvox-notmuch-show-tag-reports-actual-change-once ()
  "A public interactive Show tag wrapper preserves and reports its result."
  (with-temp-buffer
    (setq major-mode 'notmuch-show-mode)
    (let* ((message (copy-tree emacsvox-notmuch-test--show-message))
           (ems--interactive-fn-name 'notmuch-show-add-tag)
           backend-calls
           events)
      (setf (plist-get message :id) "message:one"
            (plist-get message :tags) '("inbox")
            (plist-get message :orig-tags) '("inbox"))
      (let ((start
             (emacsvox-notmuch-test--insert-show-message "Message" message)))
        (goto-char start)
        (let ((initial-point (point)))
          (emacsvox-notmuch-test--with-synthetic-show-tags
            (cl-letf
                (((symbol-function 'notmuch-tag)
                  (lambda (&rest arguments)
                    (push arguments backend-calls)))
                 ((symbol-function 'emacsvox-aural-submit)
                  (emacsvox-test--notmuch-submission-recorder
                   (lambda (event) (push event events)))))
              (should
               (eq (notmuch-show-add-tag '("+work")) 'updated))))
          (should (= (point) initial-point))
          (should (equal (plist-get message :tags) '("inbox" "work")))
          (should (= (length backend-calls) 1))
          (setq events (nreverse events))
          (should (equal (car events) '(icon task-done)))
          (should (= (length events) 3))
          (should (equal (cadr events) '(icon mail-has-attachment)))
          (should
           (string-prefix-p
            "Added work\nAlice Smith"
            (cadr (nth 2 events)))))))))

(ert-deftest emacsvox-notmuch-show-tag-no-op-is-explicit ()
  "A public Show tag no-op speaks no success cue or message summary."
  (with-temp-buffer
    (setq major-mode 'notmuch-show-mode)
    (let* ((message (copy-tree emacsvox-notmuch-test--show-message))
           (ems--interactive-fn-name 'notmuch-show-add-tag)
           backend-calls
           events)
      (setf (plist-get message :id) "message:one"
            (plist-get message :tags) '("work")
            (plist-get message :orig-tags) '("work"))
      (let ((start
             (emacsvox-notmuch-test--insert-show-message "Message" message)))
        (goto-char start)
        (let ((initial-point (point)))
          (emacsvox-notmuch-test--with-synthetic-show-tags
            (cl-letf
                (((symbol-function 'notmuch-tag)
                  (lambda (&rest arguments)
                    (push arguments backend-calls)))
                 ((symbol-function 'emacsvox-aural-submit)
                  (emacsvox-test--notmuch-submission-recorder
                   (lambda (event) (push event events)))))
              (should-not (notmuch-show-add-tag '("+work")))))
          (should (= (point) initial-point))
          (should (equal (plist-get message :tags) '("work")))
          (should (= (length backend-calls) 1))
          (should
           (equal (nreverse events) '((speak "Tags unchanged")))))))))

(ert-deftest emacsvox-notmuch-show-tag-all-compares-every-message ()
  "Thread-wide Show tagging reports a change made to any message."
  (with-temp-buffer
    (setq major-mode 'notmuch-show-mode)
    (let* ((first (copy-tree emacsvox-notmuch-test--show-message))
           (second (copy-tree emacsvox-notmuch-test--show-message))
           (ems--interactive-fn-name 'notmuch-show-tag-all)
           backend-calls
           events)
      (setf (plist-get first :id) "message:one"
            (plist-get first :tags) '("work")
            (plist-get first :orig-tags) '("work")
            (plist-get second :id) "message:two"
            (plist-get second :tags) '("inbox")
            (plist-get second :orig-tags) '("inbox")
            (plist-get (plist-get second :headers) :From) "Bob Jones")
      (let ((first-start
             (emacsvox-notmuch-test--insert-show-message "First" first))
            (second-start
             (emacsvox-notmuch-test--insert-show-message "Second" second)))
        (goto-char second-start)
        (emacsvox-notmuch-test--with-synthetic-show-tags
          (cl-letf
              (((symbol-function 'notmuch-tag)
                (lambda (&rest arguments)
                  (push arguments backend-calls)))
               ((symbol-function 'emacsvox-aural-submit)
                (emacsvox-test--notmuch-submission-recorder
                 (lambda (event) (push event events)))))
            (should-not (notmuch-show-tag-all '("+work")))))
        (should (= (length backend-calls) 1))
        (should (member "work" (plist-get first :tags)))
        (should (member "work" (plist-get second :tags)))
        (should (= (point) second-start))
        (should (= first-start (point-min)))
        (setq events (nreverse events))
        (should (equal (car events) '(icon task-done)))
        (should (= (length events) 2))
        (should (equal (cadr events) '(speak "Added work. 2 messages targeted")))))))

(ert-deftest emacsvox-notmuch-direct-tag-errors-do-not-announce ()
  "A failed public tag command re-signals without feedback."
  (with-temp-buffer
    (setq major-mode 'notmuch-search-mode)
    (let* ((result (copy-tree emacsvox-notmuch-test--search-result))
           (ems--interactive-fn-name 'notmuch-search-add-tag)
           events)
      (setf (plist-get result :thread) "thread:one"
            (plist-get result :tags) '("inbox")
            (plist-get result :orig-tags) '("inbox"))
      (let ((start
             (emacsvox-notmuch-test--insert-rendered-search-result result)))
        (goto-char start)
        (cl-letf
            (((symbol-function 'notmuch-search-find-stable-query-region)
              (lambda (&rest _) "thread:one"))
             ((symbol-function 'notmuch-tag)
              (lambda (&rest _) (error "Synthetic tag failure")))
             ((symbol-function 'emacsvox-aural-submit)
              (lambda (&rest arguments) (push arguments events))))
          (should-error
           (notmuch-search-add-tag '("+work") start start)
           :type 'error))
        (should-not events)
        (should
         (equal
          (plist-get (notmuch-search-get-result) :tags)
          '("inbox")))))))

(ert-deftest emacsvox-notmuch-programmatic-direct-tag-remains-silent ()
  "Programmatic public tag calls still change state without feedback."
  (with-temp-buffer
    (setq major-mode 'notmuch-search-mode)
    (let ((result (copy-tree emacsvox-notmuch-test--search-result))
          events)
      (setf (plist-get result :thread) "thread:one"
            (plist-get result :tags) '("inbox")
            (plist-get result :orig-tags) '("inbox"))
      (let ((start
             (emacsvox-notmuch-test--insert-rendered-search-result result)))
        (goto-char start)
        (cl-letf
            (((symbol-function 'notmuch-search-find-stable-query-region)
              (lambda (&rest _) "thread:one"))
             ((symbol-function 'notmuch-tag) (lambda (&rest _) nil))
             ((symbol-function 'emacsvox-aural-submit)
              (lambda (&rest arguments) (push arguments events))))
          (notmuch-search-add-tag '("+work") start start))
        (should
         (member
          "work" (plist-get (notmuch-search-get-result) :tags)))
        (should-not events)))))

(ert-deftest emacsvox-notmuch-status-tag-changes-remain-nonverbal ()
  "Status changes use cues without speaking status names."
  (let ((message (copy-tree emacsvox-notmuch-test--show-message))
        captured)
    (setf (plist-get message :tags) '("inbox" "flagged")
          (plist-get message :orig-tags) '("inbox" "flagged"))
    (cl-letf
        (((symbol-function 'emacsvox-aural-submit)
          (lambda (content &rest arguments)
            (setq captured (cons content arguments)))))
      (emacsvox-notmuch--tag-operation-feedback
       '("+flagged" "-unread")
       emacsvox-notmuch-show-status-icons
       message t))
    (pcase-let* ((`(,content . ,arguments) captured)
                 (facts (plist-get arguments :facts))
                 (actions
                  (plist-get arguments :compatibility-actions)))
      (should-not (string-match-p "flagged\\|unread" content))
      (should (string-match-p "2 attachments" content))
      (should
       (equal
        (plist-get facts :states)
        '(flagged has-attachments)))
      (should
     (equal
        (mapcar
         (lambda (action)
           (list
            (emacsvox-aural-compatibility-action-value action)
            (emacsvox-aural-compatibility-action-phase action)))
         actions)
        '((deselect-object before)
          (mark-object before)
          (mail-has-attachment before)))))))

(ert-deftest emacsvox-notmuch-tag-undo-describes-operation ()
  "Undo names the inverse once without exposing the query or promising a restore."
  (require 'emacsvox-test-speech)
  (dolist (fixture '((notmuch-search-mode search)
                     (notmuch-show-mode thread)
                     (notmuch-tree-mode tree)
                     (notmuch-tree-mode unthreaded t)))
    (with-temp-buffer
      (setq major-mode (car fixture))
      (setq-local notmuch-tree-unthreaded (nth 2 fixture))
      (let ((notmuch-tag-history
             (list (list :query "id:private-id" :tag-changes
                         (list "+flagged" "-inbox" (propertize "+private-tag" 'secret ?*)))))
            (notmuch-buffer-refresh-function nil)
            (emacsvox-speak-messages nil)
            backend)
        (cl-letf (((symbol-function 'notmuch-tag)
                   (lambda (&rest args) (push args backend))))
          (pcase-let* ((`(,wire ,plans ,history ,log)
                        (emacsvox-test--command-output 'notmuch-tag-undo))
                       (plan (car plans))
                       (facts (emacsvox-aural-concrete-plan-facts plan)))
            (should (equal backend
                           '(("id:private-id" ("-flagged" "+inbox" "-private-tag") t))))
            (should-not notmuch-tag-history)
            (should (= (length plans) 1))
            (should (string-match-p "Undo.*Remove flagged.*Add inbox"
                                    (replace-regexp-in-string "\n" " " wire)))
            (should (string-search "private-tag" wire))
            (should-not (string-search "private-id" wire))
            (should-not (string-match-p "private-" (concat history log (prin1-to-string plans))))
            (should (eq (plist-get (emacsvox-aural-concrete-plan-context plan) :module)
                        'notmuch))
            (should (eq (plist-get facts :mail-action-kind) 'tag-undo))
            (should (eq (plist-get facts :mail-view-kind) (cadr fixture)))
            (should (string-match-p "tag-undo" history)))
          (should-error (call-interactively #'notmuch-tag-undo))
          (should (= (length backend) 1)))))))

(ert-deftest emacsvox-notmuch-tag-undo-retains-refresh-errors ()
  "A delayed refresh after undo reports failure, and only failure."
  (dolist (status '(0 1))
    (with-temp-buffer
      (notmuch-search-mode)
      (let ((buffer (current-buffer))
            (notmuch-tag-history '((:query "thread:one" :tag-changes ("-inbox"))))
            (notmuch-buffer-refresh-function
             (lambda ()
               (interactive)
               (emacsvox-notmuch--track-search-process 'refresh)))
            properties events)
        (emacsvox-notmuch-test--with-fake-search-process
            ('process buffer properties 'exit status)
          (cl-letf (((symbol-function 'notmuch-tag) #'ignore)
                    ((symbol-function 'emacsvox-aural-submit)
                     (emacsvox-test--notmuch-submission-recorder
                      (lambda (event) (push event events))))
                    ((symbol-function 'emacsvox-notmuch--search-completion-feedback)
                     (lambda (&rest args) (push (car (last args)) events))))
            (call-interactively #'notmuch-tag-undo)
            (should (eq emacsvox-notmuch--tracked-search-process 'process))
            (emacsvox--advice-notmuch-search-process-sentinel-after 'process nil)
            (should-not emacsvox-notmuch--tracked-search-process)
            (should (equal (nreverse events)
                           (append '((speak "Undo. Add inbox"))
                                   (when (= 1 status) '("Search refresh failed")))))))))))

(ert-deftest emacsvox-notmuch-tag-menu-uses-active-region ()
  "The chosen action can affect two threads while point is on the third."
  (with-temp-buffer
    (notmuch-search-mode)
    (let ((inhibit-read-only t)
          (transient-mark-mode t)
          (notmuch-tagging-keys '(("a" ("-inbox") "Archive")))
          start events queries)
      (dolist (id '("one" "two" "three"))
        (let ((entry (copy-tree emacsvox-notmuch-test--search-result)))
          (setf (plist-get entry :thread) id
                (plist-get entry :query) (list (concat "thread:" id) nil))
          (setq start (emacsvox-notmuch-test--insert-rendered-search-result entry))))
      (goto-char start)
      (set-mark (point-min))
      (cl-letf (((symbol-function 'notmuch-jump)
                 (lambda (choices _prompt)
                   (funcall (nth 2 (assoc "a" choices)))))
                ((symbol-function 'notmuch-tag)
                 (lambda (query _changes &rest _) (push query queries)))
                ((symbol-function 'emacsvox-aural-submit)
                 (emacsvox-test--notmuch-submission-recorder
                  (lambda (event) (push event events)))))
        (call-interactively (key-binding "k"))
        (should (= (length queries) 1))
        (should (string-match-p "thread:two" (car queries)))
        (should-not (string-match-p "thread:three" (car queries)))
        (should (equal (nreverse events)
                       '((icon task-done) (speak "Removed inbox. 2 threads targeted"))))))))

(ert-deftest emacsvox-notmuch-tag-menu-search ()
  "A menu choice can affect messages without changing a thread's tag union."
  (dolist (count '(1 3))
    (with-temp-buffer
      (notmuch-search-mode)
      (let ((inhibit-read-only t)
            (notmuch-tagging-keys '(("f" ("+flagged") "Flag")))
            (entry (copy-tree emacsvox-notmuch-test--search-result))
            backend events)
        (setf (plist-get entry :thread) "one"
              (plist-get entry :total) count
              (plist-get entry :matched) count
              (plist-get entry :query) '("thread:one" nil))
        (emacsvox-notmuch-test--insert-rendered-search-result entry)
        (goto-char (point-min))
        (cl-letf (((symbol-function 'notmuch-jump)
                   (lambda (choices _prompt)
                     (funcall (nth 2 (assoc "f" choices)))))
                  ((symbol-function 'notmuch-tag)
                   (lambda (_query changes &rest _) (push changes backend)))
                  ((symbol-function 'emacsvox-aural-submit)
                   (emacsvox-test--notmuch-submission-recorder
                    (lambda (event) (push event events)))))
          (call-interactively (key-binding "k"))
          (should (equal backend '(("+flagged"))))
          (should (equal events
                         (if (= count 1)
                             '((speak "Tags unchanged"))
                           '((speak "Tag changes applied"))))))))))

(ert-deftest emacsvox-notmuch-tag-menu-show ()
  "Check a real menu action, a repeat, reverse tagging and no choice."
  (with-temp-buffer
    (notmuch-show-mode)
    (let ((notmuch-tagging-keys '(("t" ("+work") "Work")))
          (emacsvox-notmuch-show-message-fields '(subject))
          (emacsvox-notmuch-show-status-icons nil)
          (choice "t")
          events backend)
      (emacsvox-notmuch-test--insert-quote-mail
       "Apricot" '((:id 1 :content-type "text/plain" :content "Text")))
      (goto-char (point-min))
      (cl-letf (((symbol-function 'notmuch-jump)
                 (lambda (choices _prompt)
                   (when choice (funcall (nth 2 (assoc choice choices))))))
                ((symbol-function 'notmuch-tag)
                 (lambda (_query changes &rest _) (push changes backend)))
                ((symbol-function 'emacsvox-aural-submit)
                 (emacsvox-test--notmuch-submission-recorder
                  (lambda (event) (push event events)))))
        (call-interactively (key-binding "k"))
        (should (equal (nreverse events)
                       '((icon task-done) (speak "Added work\nApricot"))))
        (setq events nil)
        (call-interactively (key-binding "k"))
        (should (equal events '((speak "Tags unchanged"))))
        (setq events nil)
        (let ((current-prefix-arg '(4)))
          (call-interactively (key-binding "k")))
        (should (equal (nreverse events)
                       '((icon task-done) (speak "Removed work\nApricot"))))
        (setq choice nil events nil)
        (call-interactively (key-binding "k"))
        (should-not events)
        (should (equal backend '(("-work") ("+work") ("+work"))))))))

(ert-deftest emacsvox-notmuch-automatic-mark-read-remains-silent ()
  "Programmatic mark-seen activity does not produce action feedback."
  (with-temp-buffer
    (setq major-mode 'notmuch-show-mode)
    (let ((tag-states
           '(("inbox" "unread")
             ("inbox")))
          (calls 0)
          events)
      (cl-letf
          (((symbol-function 'emacsvox-notmuch--current-tags)
            (lambda () (pop tag-states)))
           ((symbol-function 'emacsvox-notmuch--show-tag-feedback)
            (lambda (changes) (push changes events))))
        (should
         (eq
          (emacsvox--advice-notmuch-show-mark-read-around
           (lambda ()
             (cl-incf calls)
             'read))
          'read)))
      (should (= calls 1))
      (should-not events))))

(ert-deftest emacsvox-notmuch-manual-mark-read-reports-status-change ()
  "An explicit read-state command reports its structured status change."
  (with-temp-buffer
    (setq major-mode 'notmuch-show-mode)
    (let ((ems--interactive-fn-name 'notmuch-show-mark-read)
          (tag-states
           '(("inbox" "unread")
             ("inbox")))
          feedback)
      (cl-letf
          (((symbol-function 'emacsvox-notmuch--current-tags)
            (lambda () (pop tag-states)))
           ((symbol-function 'emacsvox-notmuch--show-tag-feedback)
            (lambda (changes) (setq feedback changes))))
        (emacsvox--advice-notmuch-show-mark-read-around
         (lambda () 'read)))
      (should (equal feedback '("-unread"))))))

(ert-deftest emacsvox-notmuch-show-archive-message-reports-actual-change ()
  "Public message archive and unarchive report actual mutations."
  (dolist
      (case
       '((nil ("inbox" "work") "Archived message" close-object nil)
         (t ("work") "Unarchived message" open-object t)))
    (with-temp-buffer
      (setq major-mode 'notmuch-show-mode)
      (let* ((unarchive (nth 0 case))
             (message (copy-tree emacsvox-notmuch-test--show-message))
             (notmuch-archive-tags '("-inbox"))
             (ems--interactive-fn-name 'notmuch-show-archive-message)
             backend-calls submissions)
        (setf (plist-get message :id) "message:one"
              (plist-get message :tags) (copy-sequence (nth 1 case))
              (plist-get message :orig-tags) (copy-sequence (nth 1 case)))
        (emacsvox-notmuch-test--insert-show-message "message" message)
        (goto-char (point-min))
        (emacsvox-notmuch-test--with-synthetic-show-tags
          (cl-letf
              (((symbol-function 'notmuch-tag)
                (lambda (&rest arguments)
                  (push arguments backend-calls)))
               ((symbol-function 'emacsvox-aural-submit)
                (lambda (content &rest arguments)
                  (push
                   (cons (substring-no-properties content) arguments)
                   submissions))))
            (should
             (eq (notmuch-show-archive-message unarchive) 'updated))))
        (should (= (length backend-calls) 1))
        (should
         (eq
          (and (member "inbox" (plist-get message :tags)) t)
          (nth 4 case)))
        (should (= (length submissions) 1))
        (pcase-let* ((`(,content . ,arguments) (car submissions))
                     (facts (plist-get arguments :facts))
                     (actions
                      (mapcar
                       #'emacsvox-aural-compatibility-action-value
                       (plist-get arguments :compatibility-actions))))
          (should (string-prefix-p (nth 2 case) content))
          (should
           (equal
            facts
            '(:role message :mail-action-kind archive
              :events (operation-completed))))
          (should (eq (car actions) (nth 3 case))))))))

(ert-deftest emacsvox-notmuch-show-archive-no-ops-are-truthful ()
  "Configured and disabled message archive no-ops have distinct outcomes."
  (dolist
      (case
       '((("-inbox") ("work") "Archive tags unchanged")
         (nil ("inbox") "Archive tags are not configured")))
    (with-temp-buffer
      (setq major-mode 'notmuch-show-mode)
      (let* ((notmuch-archive-tags (nth 0 case))
             (message (copy-tree emacsvox-notmuch-test--show-message))
             (ems--interactive-fn-name 'notmuch-show-archive-message)
             backend-calls submissions)
        (setf (plist-get message :id) "message:one"
              (plist-get message :tags) (copy-sequence (nth 1 case))
              (plist-get message :orig-tags) (copy-sequence (nth 1 case)))
        (emacsvox-notmuch-test--insert-show-message "message" message)
        (goto-char (point-min))
        (emacsvox-notmuch-test--with-synthetic-show-tags
          (cl-letf
              (((symbol-function 'notmuch-tag)
                (lambda (&rest arguments)
                  (push arguments backend-calls)))
               ((symbol-function 'emacsvox-aural-submit)
                (lambda (content &rest arguments)
                  (push
                   (cons (substring-no-properties content) arguments)
                   submissions))))
            (should-not (notmuch-show-archive-message))))
        (should-not backend-calls)
        (should (equal (plist-get message :tags) (nth 1 case)))
        (should (= (length submissions) 1))
        (pcase-let* ((`(,content . ,arguments) (car submissions))
                     (facts (plist-get arguments :facts)))
          (should (equal content (nth 2 case)))
          (should
           (equal facts '(:role message :mail-action-kind archive)))
          (should-not (plist-get facts :events))
          (should-not
           (plist-get arguments :compatibility-actions)))))))

(ert-deftest emacsvox-notmuch-show-archive-thread-observes-every-message ()
  "A public thread archive derives success from all shown messages."
  (with-temp-buffer
    (setq major-mode 'notmuch-show-mode)
    (let* ((first (copy-tree emacsvox-notmuch-test--show-message))
           (second (copy-tree emacsvox-notmuch-test--show-message))
           (notmuch-archive-tags '("-inbox"))
           (ems--interactive-fn-name 'notmuch-show-archive-thread)
           backend-calls submissions)
      (setf (plist-get first :id) "message:one"
            (plist-get first :tags) '("inbox")
            (plist-get first :orig-tags) '("inbox")
            (plist-get second :id) "message:two"
            (plist-get second :tags) nil
            (plist-get second :orig-tags) nil)
      (emacsvox-notmuch-test--insert-show-message "first" first)
      (emacsvox-notmuch-test--insert-show-message "second" second)
      (goto-char (point-min))
      (emacsvox-notmuch-test--with-synthetic-show-tags
        (cl-letf
            (((symbol-function 'notmuch-tag)
              (lambda (&rest arguments)
                (push arguments backend-calls)))
             ((symbol-function 'emacsvox-aural-submit)
              (lambda (content &rest arguments)
                (push
                 (cons (substring-no-properties content) arguments)
                 submissions))))
          (should-not (notmuch-show-archive-thread))))
      (should (= (length backend-calls) 1))
      (should-not (member "inbox" (plist-get first :tags)))
      (should-not (plist-get second :tags))
      (should (= (length submissions) 1))
      (should
       (string-prefix-p "Archived thread\n" (caar submissions)))
      (should
       (equal
        (plist-get (cdar submissions) :facts)
        '(:role message-thread :mail-action-kind archive
          :events (operation-completed)))))))

(ert-deftest emacsvox-notmuch-show-archive-wrapper-has-one-owner ()
  "Archive-and-move wrappers report one outcome followed by the destination."
  (dolist
      (case
       '((("inbox") "Archived message" t)
         (("work") "Archive tags unchanged" nil)))
    (with-temp-buffer
      (setq major-mode 'notmuch-show-mode)
      (let* ((first (copy-tree emacsvox-notmuch-test--show-message))
             (second (copy-tree emacsvox-notmuch-test--show-message))
             (notmuch-archive-tags '("-inbox"))
             (ems--interactive-fn-name
              'notmuch-show-archive-message-then-next-or-exit)
             backend-calls submissions)
        (setf (plist-get first :id) "message:one"
              (plist-get first :tags) (copy-sequence (nth 0 case))
              (plist-get first :orig-tags) (copy-sequence (nth 0 case))
              (plist-get second :id) "message:two"
              (plist-get second :tags) '("work")
              (plist-get second :orig-tags) '("work")
              (plist-get (plist-get second :headers) :From)
              "Bob Jones <bob@example.com>")
        (emacsvox-notmuch-test--insert-show-message "first" first)
        (emacsvox-notmuch-test--insert-show-message "second" second)
        (goto-char (point-min))
        (emacsvox-notmuch-test--with-synthetic-show-tags
          (cl-letf
              (((symbol-function 'notmuch-tag)
                (lambda (&rest arguments)
                  (push arguments backend-calls)))
               ((symbol-function 'notmuch-show-next-open-message)
                (lambda (&optional _)
                  (forward-line 1)
                  'moved))
               ((symbol-function 'emacsvox-aural-submit)
                (lambda (content &rest arguments)
                  (push
                   (cons (substring-no-properties content) arguments)
                   submissions))))
            (should
             (eq
              (notmuch-show-archive-message-then-next-or-exit)
              'moved))))
        (should (= (length backend-calls) (if (nth 2 case) 1 0)))
        (should (= (length submissions) 1))
        (pcase-let* ((`(,content . ,arguments) (car submissions))
                     (facts (plist-get arguments :facts))
                     (actions
                      (mapcar
                       #'emacsvox-aural-compatibility-action-value
                       (plist-get arguments :compatibility-actions))))
          (should
           (string-prefix-p
            (concat (nth 1 case) "\nBob Jones") content))
          (if (nth 2 case)
              (progn
                (should
                 (equal (plist-get facts :events)
                        '(operation-completed)))
                (should (eq (car actions) 'close-object)))
            (should-not (plist-get facts :events))
            (should-not (memq 'close-object actions))
            (should-not (memq 'open-object actions))))))))

(ert-deftest emacsvox-notmuch-search-archive-reports-state-and-destination ()
  "Search archive distinguishes changed, reversed, unchanged, and disabled."
  (dolist
      (case
       '((:config ("-inbox") :unarchive nil :tags ("inbox" "work")
          :inbox-after nil :text "Archived thread" :cue close-object
          :backend 1)
         (:config ("-inbox") :unarchive t :tags ("work")
          :inbox-after t :text "Unarchived thread" :cue open-object
          :backend 1)
         (:config ("-inbox") :unarchive nil :tags ("work")
          :inbox-after nil :text "Archive tags unchanged" :backend 1)
         (:config nil :unarchive nil :tags ("inbox" "work")
          :inbox-after t :text "Archive tags are not configured"
          :backend 0)))
    (with-temp-buffer
      (setq major-mode 'notmuch-search-mode)
      (let* ((first (copy-tree emacsvox-notmuch-test--search-result))
             (second (copy-tree emacsvox-notmuch-test--search-result))
             (notmuch-archive-tags (plist-get case :config))
             (ems--interactive-fn-name 'notmuch-search-archive-thread)
             backend-calls submissions)
        (setf (plist-get first :thread) "thread:one"
              (plist-get first :tags) (copy-sequence (plist-get case :tags))
              (plist-get first :orig-tags)
              (copy-sequence (plist-get case :tags))
              (plist-get second :thread) "thread:two"
              (plist-get second :authors) "Bob Jones"
              (plist-get second :subject) "Destination"
              (plist-get second :tags) '("work")
              (plist-get second :orig-tags) '("work"))
        (let ((first-start
               (emacsvox-notmuch-test--insert-rendered-search-result first)))
          (emacsvox-notmuch-test--insert-rendered-search-result second)
          (goto-char first-start)
          (cl-letf
              (((symbol-function 'notmuch-search-find-stable-query-region)
                (lambda (&rest _) "thread:one"))
               ((symbol-function 'notmuch-tag)
                (lambda (&rest arguments)
                  (push arguments backend-calls)))
               ((symbol-function 'emacsvox-aural-submit)
                (lambda (content &rest arguments)
                  (push
                   (cons (substring-no-properties content) arguments)
                   submissions))))
            (let ((result
                   (notmuch-search-archive-thread
                    (plist-get case :unarchive) first-start first-start)))
              (should (integerp result))
              (should (= result (point))))))
        (should
         (equal
          (plist-get (notmuch-search-get-result) :thread)
          "thread:two"))
        (should
         (eq
          (and
           (member
            "inbox"
            (plist-get (notmuch-search-get-result (point-min)) :tags))
           t)
          (plist-get case :inbox-after)))
        (should (= (length backend-calls) (plist-get case :backend)))
        (should (= (length submissions) 1))
        (pcase-let* ((`(,content . ,arguments) (car submissions))
                     (facts (plist-get arguments :facts))
                     (actions
                      (mapcar
                       #'emacsvox-aural-compatibility-action-value
                       (plist-get arguments :compatibility-actions))))
          (should
           (string-prefix-p
            (concat (plist-get case :text) "\nBob Jones") content))
          (if-let* ((cue (plist-get case :cue)))
              (progn
                (should
                 (equal (plist-get facts :events)
                        '(operation-completed)))
                (should (eq (car actions) cue)))
            (should-not (plist-get facts :events))
            (should-not (memq 'close-object actions))
            (should-not (memq 'open-object actions))))))))

(ert-deftest emacsvox-notmuch-space-archive-reports-state-before-destination ()
  "Space reports a real thread change or disabled configuration before moving."
  (dolist
      (case
       '((("-inbox") "Archived thread" 1 t)
         (nil "Archive tags are not configured" 0 nil)))
    (with-temp-buffer
      (setq major-mode 'notmuch-show-mode)
      (let* ((message (copy-tree emacsvox-notmuch-test--show-message))
             (destination (copy-tree emacsvox-notmuch-test--search-result))
             (notmuch-archive-tags (nth 0 case))
             (ems--interactive-fn-name 'notmuch-show-advance-and-archive)
             backend-calls submissions)
        (setf (plist-get message :id) "message:one"
              (plist-get message :tags) '("inbox")
              (plist-get message :orig-tags) '("inbox")
              (plist-get destination :thread) "thread:two"
              (plist-get destination :authors) "Bob Jones"
              (plist-get destination :subject) "Destination"
              (plist-get destination :tags) '("work")
              (plist-get destination :orig-tags) '("work"))
        (emacsvox-notmuch-test--insert-show-message "message" message)
        (goto-char (point-max))
        (emacsvox-notmuch-test--with-synthetic-show-tags
          (cl-letf
              (((symbol-function 'notmuch-show-advance) (lambda () t))
               ((symbol-function 'notmuch-tag)
                (lambda (&rest arguments)
                  (push arguments backend-calls)))
               ((symbol-function 'notmuch-show-next-thread)
                (lambda (&rest _)
                  (let ((inhibit-read-only t))
                    (erase-buffer)
                    (setq major-mode 'notmuch-search-mode)
                    (emacsvox-notmuch-test--insert-rendered-search-result
                     destination)
                    (goto-char (point-min)))
                  'moved))
               ((symbol-function 'emacsvox-aural-submit)
                (lambda (content &rest arguments)
                  (push
                   (cons (substring-no-properties content) arguments)
                   submissions))))
            (should
             (eq (notmuch-show-advance-and-archive) 'moved))))
        (should (= (length backend-calls) (nth 2 case)))
        (should
         (eq (and (member "inbox" (plist-get message :tags)) t)
             (not (nth 3 case))))
        (should (= (length submissions) 1))
        (pcase-let* ((`(,content . ,arguments) (car submissions))
                     (facts (plist-get arguments :facts))
                     (actions
                      (mapcar
                       #'emacsvox-aural-compatibility-action-value
                       (plist-get arguments :compatibility-actions))))
          (should
           (string-prefix-p (concat (nth 1 case) "\nBob Jones") content))
          (if (nth 3 case)
              (progn
                (should
                 (equal (plist-get facts :events)
                        '(operation-completed)))
                (should (eq (car actions) 'close-object)))
            (should-not (plist-get facts :events))
            (should-not (memq 'close-object actions))))))))

(ert-deftest emacsvox-notmuch-archive-errors-do-not-announce ()
  "A failed public archive re-signals without changing tags or announcing."
  (with-temp-buffer
    (setq major-mode 'notmuch-show-mode)
    (let* ((message (copy-tree emacsvox-notmuch-test--show-message))
           (notmuch-archive-tags '("-inbox"))
           (ems--interactive-fn-name 'notmuch-show-archive-message)
           submissions)
      (setf (plist-get message :id) "message:one"
            (plist-get message :tags) '("inbox")
            (plist-get message :orig-tags) '("inbox"))
      (emacsvox-notmuch-test--insert-show-message "message" message)
      (goto-char (point-min))
      (emacsvox-notmuch-test--with-synthetic-show-tags
        (cl-letf
            (((symbol-function 'notmuch-tag)
              (lambda (&rest _) (error "Synthetic archive failure")))
             ((symbol-function 'emacsvox-aural-submit)
              (lambda (&rest arguments) (push arguments submissions))))
          (should-error (notmuch-show-archive-message) :type 'error)))
      (should (equal (plist-get message :tags) '("inbox")))
      (should-not submissions))))

(ert-deftest emacsvox-notmuch-programmatic-archive-remains-silent ()
  "Programmatic archive calls still mutate without user feedback."
  (with-temp-buffer
    (setq major-mode 'notmuch-show-mode)
    (let* ((message (copy-tree emacsvox-notmuch-test--show-message))
           (notmuch-archive-tags '("-inbox"))
           backend-calls submissions)
      (setf (plist-get message :id) "message:one"
            (plist-get message :tags) '("inbox")
            (plist-get message :orig-tags) '("inbox"))
      (emacsvox-notmuch-test--insert-show-message "message" message)
      (goto-char (point-min))
      (emacsvox-notmuch-test--with-synthetic-show-tags
        (cl-letf
            (((symbol-function 'notmuch-tag)
              (lambda (&rest arguments)
                (push arguments backend-calls)))
             ((symbol-function 'emacsvox-aural-submit)
              (lambda (&rest arguments) (push arguments submissions))))
          (should (eq (notmuch-show-archive-message) 'updated))))
      (should (= (length backend-calls) 1))
      (should-not (member "inbox" (plist-get message :tags)))
      (should-not submissions))))

(ert-deftest emacsvox-notmuch-search-completion-style-is-customizable ()
  "Search completion defaults to the approved interaction-aware policy."
  (should (custom-variable-p 'emacsvox-notmuch-search-completion-style))
  (should (eq (default-value 'emacsvox-notmuch-search-completion-style)
              'adaptive)))

(ert-deftest emacsvox-notmuch-search-identifies-user-owned-entry-paths ()
  "Direct, Hello, filter, toggle, and refresh searches retain their owner."
  (dolist
      (case
       '((notmuch-search notmuch-search search)
         (widget-button-press widget-button-press search)
         (notmuch-search-filter notmuch-search-filter search)
         (notmuch-search-toggle-order notmuch-search-toggle-order search)
         (notmuch-search-refresh-view notmuch-search-refresh-view refresh)
         (notmuch-refresh-this-buffer notmuch-refresh-this-buffer refresh)
         (nil nil nil)
         (notmuch-refresh-all-buffers notmuch-refresh-all-buffers nil)
         (notmuch-search-refresh-view notmuch-refresh-all-buffers nil)))
    (let ((ems--interactive-fn-name (nth 0 case))
          (this-command (nth 1 case)))
      (should (eq (emacsvox-notmuch--search-request-kind) (nth 2 case))))))

(ert-deftest emacsvox-notmuch-delayed-search-defers-result-presentation ()
  "A running search gets a progress cue without premature empty speech."
  (let ((buffer (generate-new-buffer " *emacsvox-notmuch-running-test*"))
        properties events)
    (unwind-protect
        (save-window-excursion
          (set-window-buffer (selected-window) buffer)
          (with-current-buffer buffer
            (emacsvox-notmuch-test--with-fake-search-process
                ('process buffer properties 'run 0)
              (cl-letf
                  (((symbol-function 'emacsvox-aural-submit-actions)
                    (lambda (&rest arguments)
                      (push
                       (mapcar
                        #'emacsvox-aural-compatibility-action-value
                        (plist-get arguments :compatibility-actions))
                       events)
                      'submission))
                   ((symbol-function 'emacsvox-aural-submit)
                    (lambda (&rest _)
                      (ert-fail "Search spoke content before it completed")))
                   ((symbol-function 'emacsvox-aural-submit-notification)
                    (lambda (&rest _)
                      (ert-fail "Search notified before it completed"))))
                (let ((ems--interactive-fn-name 'notmuch-search)
                      (this-command 'notmuch-search))
                  (should
                   (eq
                    (emacsvox--advice-notmuch-search-around
                     (lambda () 'started))
                    'started))))
              (should
               (equal
                (alist-get
                 emacsvox-notmuch--search-process-property properties)
                (list :kind 'search :interacted nil
                      :destination (cons (selected-frame) nil))))
              (should (eq emacsvox-notmuch--tracked-search-process 'process))
              (should
               (memq #'emacsvox-notmuch--note-search-interaction
                     pre-command-hook)))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))
    (should (equal events '((progress))))))

(ert-deftest emacsvox-notmuch-search-callbacks-use-the-original-speech-workers ()
  "A delayed first row and completion belong to the connection that ran the search."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (setq major-mode 'notmuch-search-mode)
      (let* ((frame (selected-frame))
             (main (make-pipe-process :name "Notmuch main test" :noquery t))
             (notify (make-pipe-process :name "Notmuch notify test" :noquery t))
             (search (make-process :name "Notmuch search test" :buffer (current-buffer)
                                   :command '("cat") :connection-type 'pipe :sentinel #'ignore
                                   :noquery t))
             (emacsvox-notmuch-search-completion-style 'adaptive)
             heard)
        (unwind-protect
            (cl-letf (((symbol-function 'input-pending-p) (lambda () nil))
                      ((symbol-function 'emacsvox-notmuch--announce-search-start) #'ignore)
                      ((symbol-function 'emacsvox-notmuch-speak-search-result)
                       (lambda (row) (push (list tts-speaker-process (plist-get row :thread)) heard)))
                      ((symbol-function 'emacsvox-notmuch--notify-search-feedback)
                       (lambda (_facts _icon text) (push (list tts-notify-process text) heard))))
              (emacsvox-frame-speech-attach frame main notify)
              (emacsvox-notmuch--track-search-process 'search)
              (emacsvox-notmuch-test--insert-search-result "First" '(:thread "first"))
              (goto-char (point-min))
              (emacsvox--advice-notmuch-search-process-filter-after search "")
              (let ((state (process-get search emacsvox-notmuch--search-process-property)))
                (process-send-eof search)
                (while (process-live-p search) (accept-process-output search 0.1))
                (emacsvox--advice-notmuch-search-process-sentinel-after search "")
                (should (equal (reverse heard) (list (list main "first")
                                                     (list notify "Search complete, 1 thread"))))
                (emacsvox-frame-speech-detach frame)
                (process-put search emacsvox-notmuch--search-process-property state)
                (emacsvox--advice-notmuch-search-process-sentinel-after search "")
                (should (= 2 (length heard)))
                (should-not (process-get search emacsvox-notmuch--search-process-property))))
          (emacsvox-frame-speech-detach frame)
          (dolist (process (list search main notify)) (delete-process process)))))))

(ert-deftest emacsvox-notmuch-streamed-first-result-speaks-before-completion ()
  "Partial output speaks the first complete row once while search still runs."
  (let ((buffer (generate-new-buffer " *notmuch streaming test*"))
        (parser (generate-new-buffer " *notmuch streaming parser*"))
        (notmuch-hl-line nil)
        properties spoken notifications occasions)
    (unwind-protect
        (save-window-excursion
          (set-window-buffer (selected-window) buffer)
          (with-current-buffer buffer
            (setq major-mode 'notmuch-search-mode)
            (setq properties (list (cons 'parse-buf parser)))
            (emacsvox-notmuch-test--with-fake-search-process
                ('process buffer properties 'run 0)
              (cl-letf
                  (((symbol-function 'input-pending-p) (lambda () nil))
                   ((symbol-function 'emacsvox-aural-submit-actions) #'ignore)
                   ((symbol-function 'emacsvox-aural-submit)
                    (lambda (content &rest arguments)
                      (should (eq (process-status 'process) 'run))
                      (push (substring-no-properties content) spoken)
                      (push (plist-get arguments :occasion) occasions)))
                   ((symbol-function 'emacsvox-aural-submit-notification)
                    (lambda (content &rest _) (push content notifications))))
                (emacsvox-notmuch--track-search-process 'search)
                ;; The opening list and partial record are not a result yet.
                (notmuch-search-process-filter 'process "((:thread \"first\" ")
                (should-not spoken)
                (notmuch-search-process-filter
                 'process
                 (concat (substring
                          (prin1-to-string emacsvox-notmuch-test--search-result) 1)
                         "\n"))
                (should (= (length spoken) 1))
                (should (equal occasions '(navigation)))
                (should (string-prefix-p "Alice Smith, Bob Jones, Project update" (car spoken)))
                (should-not notifications)
                (should (= (point) (point-min)))
                ;; More output and end-of-list must not repeat the first row.
                (notmuch-search-process-filter
                 'process
                 (concat (prin1-to-string
                          (plist-put (copy-tree emacsvox-notmuch-test--search-result)
                                     :thread "second")) ")"))
                (should (= (length spoken) 1))
                (emacsvox--advice-notmuch-search-process-sentinel-after 'process nil)
                (should-not notifications)
                (emacsvox-notmuch-test--with-fake-search-process
                    ('process buffer properties 'exit 0)
                  (emacsvox--advice-notmuch-search-process-sentinel-after 'process nil))
                (should (= (length spoken) 1))
                (should (equal notifications '("Search complete, 2 threads")))))))
      (when (buffer-live-p buffer) (kill-buffer buffer))
      (when (buffer-live-p parser) (kill-buffer parser)))))

(ert-deftest emacsvox-notmuch-initial-result-respects-search-ownership ()
  "Early output must not interrupt navigation, refreshes, or other buffers."
  (dolist (case '(interacted background pending refresh untracked summary cue silent))
    (with-temp-buffer
      (setq major-mode 'notmuch-search-mode)
      (emacsvox-notmuch-test--insert-search-result
       "First" emacsvox-notmuch-test--search-result)
      (goto-char (point-min))
      (let* ((buffer (current-buffer))
             (emacsvox-notmuch--tracked-search-process
              (unless (eq case 'untracked) 'process))
             (emacsvox-notmuch-search-completion-style
              (if (memq case '(summary cue silent)) case 'adaptive))
             (properties
              (list (cons emacsvox-notmuch--search-process-property
                          (list :kind (if (eq case 'refresh) 'refresh 'search)
                                :interacted (eq case 'interacted)
                                :destination (cons (selected-frame) nil))))))
        (emacsvox-notmuch-test--with-fake-search-process
            ('process buffer properties 'run 0)
          (cl-letf
              (((symbol-function 'input-pending-p) (lambda () (eq case 'pending)))
               ((symbol-function 'emacsvox-notmuch--search-buffer-focused-p)
                (lambda (_) (not (eq case 'background))))
               ((symbol-function 'emacsvox-notmuch-speak-search-result)
                (lambda (&rest _) (ert-fail "Unowned early result was spoken"))))
            (emacsvox--advice-notmuch-search-process-filter-after 'process "")))))))

(ert-deftest emacsvox-notmuch-initial-result-precedes-tracking ()
  "A row delivered before tracking starts is spoken without another chunk."
  (with-temp-buffer
    (setq major-mode 'notmuch-search-mode)
    (emacsvox-notmuch-test--insert-search-result "First" '(:thread "first"))
    (let ((selected (emacsvox-notmuch-test--insert-search-result
                     "Selected" '(:thread "selected")))
          (buffer (current-buffer))
          properties spoken)
      (goto-char selected)
      (emacsvox-notmuch-test--with-fake-search-process
          ('process buffer properties 'run 0)
        (cl-letf
            (((symbol-function 'input-pending-p) (lambda () nil))
             ((symbol-function 'emacsvox-notmuch--search-buffer-focused-p)
              (lambda (_) t))
             ((symbol-function 'emacsvox-notmuch--announce-search-start) #'ignore)
             ((symbol-function 'emacsvox-notmuch-speak-search-result)
              (lambda (result) (push (plist-get result :thread) spoken))))
          (emacsvox-notmuch--track-search-process 'search)
          (should (equal spoken '("selected")))
          (should (= (point) selected)))))))

(ert-deftest emacsvox-notmuch-untouched-search-speaks-final-row-and-count ()
  "A focused untouched search presents complete data once without moving."
  (let ((buffer (generate-new-buffer " *emacsvox-notmuch-complete-test*"))
        (properties
         `((,emacsvox-notmuch--search-process-property
            . (:kind search :interacted nil :destination (,(selected-frame))))))
        captured initial-point)
    (unwind-protect
        (save-window-excursion
          (set-window-buffer (selected-window) buffer)
          (with-current-buffer buffer
            (setq major-mode 'notmuch-search-mode)
            (emacsvox-notmuch-test--insert-search-result
             "First result" (copy-tree emacsvox-notmuch-test--search-result))
            (emacsvox-notmuch-test--insert-search-result
             "Second result" '(:thread "two"))
            (insert "End of search results.\n")
            (goto-char (point-min))
            (setq initial-point (point)
                  emacsvox-notmuch--tracked-search-process 'process)
            (add-hook
             'pre-command-hook
             #'emacsvox-notmuch--note-search-interaction nil t))
          (emacsvox-notmuch-test--with-fake-search-process
              ('process buffer properties 'exit 0)
            (cl-letf
                (((symbol-function 'emacsvox-aural-submit)
                  (lambda (content &rest arguments)
                    (push (cons content arguments) captured)
                    'submission))
                 ((symbol-function 'emacsvox-aural-submit-notification)
                  (lambda (&rest _)
                    (ert-fail "Untouched foreground search used notifications"))))
              (emacsvox--advice-notmuch-search-process-sentinel-after
               'process nil)))
          (should (= (length captured) 1))
          (pcase-let ((`(,content . ,arguments) (car captured)))
            (should
             (equal
              (substring-no-properties content)
              (concat
               "Search complete, 2 threads\n"
               "Alice Smith, Bob Jones, Project update, yesterday, "
               "2 of 5, inbox work")))
            (should
             (equal
              (mapcar
               #'emacsvox-aural-compatibility-action-value
               (plist-get arguments :compatibility-actions))
              '(task-done mail-unread mark-object))))
          (with-current-buffer buffer
            (should (= (point) initial-point))
            (should-not emacsvox-notmuch--tracked-search-process)
            (should-not
             (memq #'emacsvox-notmuch--note-search-interaction
                   pre-command-hook)))
          (should-not
           (alist-get emacsvox-notmuch--search-process-property properties)))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest emacsvox-notmuch-search-completion-compiles-view-and-row-facts ()
  "A search summary and its first row compile as distinct semantic objects."
  (let ((buffer (generate-new-buffer " *emacsvox-notmuch-completion-test*"))
        (emacsvox-aural-active-scheme 'default)
        (emacsvox-aural-enabled-feature-fragments nil)
        (emacsvox-aural-user-rules nil)
        (emacsvox-aural-session-rules nil)
        (emacsvox-aural-buffer-rules nil)
        (emacsvox-aural--submission-sequence 0)
        (emacsvox-use-icons t)
        (emacsvox-aural-face-presentation-enabled t)
        (voice-lock-mode t)
        spoken
        submission)
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (setq major-mode 'notmuch-search-mode))
          (cl-letf
              (((symbol-function 'notmuch-search-get-result)
                (lambda ()
                  (copy-tree emacsvox-notmuch-test--search-result)))
               ((symbol-function 'tts-speak)
                (lambda (prepared) (setq spoken prepared))))
            (setq submission
                  (emacsvox-notmuch--announce-foreground-search-complete
                   buffer 2)))
          (should (emacsvox-aural-submission-p submission))
          (should
           (eq spoken
               (emacsvox-aural-submission-prepared-content submission)))
          (let* ((plans (emacsvox-aural-submission-plans submission))
                 (summary-plans
                  (cl-remove-if-not
                   (lambda (plan)
                     (eq
                      (emacsvox-aural-concrete-plan-object-id plan)
                      'search-summary))
                   plans))
                 (result-plans
                  (cl-remove-if-not
                   (lambda (plan)
                     (eq
                      (emacsvox-aural-concrete-plan-object-id plan)
                      'search-result))
                   plans)))
            (should summary-plans)
            (should result-plans)
            (should
             (cl-every
              (lambda (plan)
                (let ((facts (emacsvox-aural-concrete-plan-facts plan)))
                  (and
                   (eq (plist-get facts :role) 'mail-view)
                   (eq (plist-get facts :mail-view-kind) 'search)
                   (not (plist-get facts :states))
                   (equal (plist-get facts :events) '(mail-view-opened)))))
              summary-plans))
            (should
             (cl-every
              (lambda (plan)
                (not
                 (plist-member
                  (emacsvox-aural-concrete-plan-facts plan)
                  :mail-view-kind)))
              result-plans))
            (should
             (cl-every
              (lambda (plan)
                (let ((facts (emacsvox-aural-concrete-plan-facts plan))
                      (context (emacsvox-aural-concrete-plan-context plan)))
                  (and
                   (eq (plist-get context :occasion) 'navigation)
                   (equal (plist-get facts :events) '(focus-entered))
                   (equal (plist-get facts :states) '(unread flagged))
                   (not (plist-member facts :mail-action-kind)))))
              result-plans))
            (should
             (cl-some
              (lambda (plan)
                (let ((facts (emacsvox-aural-concrete-plan-facts plan)))
                  (and
                   (eq (plist-get facts :role) 'field)
                   (eq (plist-get facts :field-kind) 'authors))))
              result-plans))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest emacsvox-notmuch-opening-row-matches-navigation-presentation ()
  "The opening row uses the same voices and semantic cues as navigation."
  (with-temp-buffer
    (setq major-mode 'notmuch-search-mode)
    (let ((emacsvox-aural-active-scheme 'default)
          (emacsvox-aural-enabled-feature-fragments '(mail-message-status-cues))
          (emacsvox-aural-user-rules nil)
          (emacsvox-aural-session-rules nil)
          (emacsvox-aural-buffer-rules nil)
          (emacsvox-use-icons t)
          (emacsvox-aural-face-presentation-enabled t)
          (voice-lock-mode t)
          opening spoken)
      (cl-letf (((symbol-function 'notmuch-search-get-result)
                 (lambda () emacsvox-notmuch-test--search-result))
                ((symbol-function 'tts-speak)
                 (lambda (prepared) (setq spoken prepared))))
        (setq opening
              (emacsvox-notmuch--announce-foreground-search-complete
               (current-buffer) 2))
        (emacsvox-notmuch-speak-search-result))
      (cl-labels
          ((presentation
            (plan)
            (list
             (emacsvox-aural-concrete-plan-facts plan)
             (plist-get (emacsvox-aural-concrete-plan-context plan) :occasion)
             (emacsvox-aural-concrete-content-voice-request
              (emacsvox-aural-concrete-plan-content plan))
             (mapcar #'emacsvox-aural-concrete-action-cue
                     (emacsvox-aural-concrete-plan-before plan))
             (mapcar #'emacsvox-aural-concrete-action-cue
                     (emacsvox-aural-concrete-plan-after plan)))))
        (should
         (equal
          (mapcar
           #'presentation
           (cl-remove-if-not
            (lambda (plan)
              (eq (emacsvox-aural-concrete-plan-object-id plan) 'search-result))
            (emacsvox-aural-submission-plans opening)))
          (mapcar #'presentation
                  (emacsvox-aural--submission-plans-in spoken))))))))

(ert-deftest emacsvox-notmuch-empty-search-is-explicit-after-completion ()
  "An untouched empty search reports zero only after its sentinel."
  (let ((buffer (generate-new-buffer " *emacsvox-notmuch-empty-test*"))
        (properties
         `((,emacsvox-notmuch--search-process-property
            . (:kind search :interacted nil :destination (,(selected-frame))))))
        captured)
    (unwind-protect
        (save-window-excursion
          (set-window-buffer (selected-window) buffer)
          (emacsvox-notmuch-test--with-fake-search-process
              ('process buffer properties 'exit 0)
            (cl-letf
                (((symbol-function 'emacsvox-aural-submit)
                  (lambda (content &rest arguments)
                    (setq captured (cons content arguments))
                    'submission))
                 ((symbol-function 'emacsvox-aural-submit-notification)
                  (lambda (&rest _)
                    (ert-fail "Focused empty search used notifications"))))
              (emacsvox--advice-notmuch-search-process-sentinel-after
               'process nil)))
          (should (equal (substring-no-properties (car captured))
                         "Search complete, 0 threads")))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest emacsvox-notmuch-navigation-during-search-gets-summary-only ()
  "Completion never replays a row after the user navigates streamed results."
  (let ((buffer (generate-new-buffer " *emacsvox-notmuch-interaction-test*"))
        (properties
         `((,emacsvox-notmuch--search-process-property
            . (:kind search :interacted nil :destination (,(selected-frame))))))
        events facts second-point)
    (unwind-protect
        (save-window-excursion
          (set-window-buffer (selected-window) buffer)
          (with-current-buffer buffer
            (setq major-mode 'notmuch-search-mode)
            (emacsvox-notmuch-test--insert-search-result
             "First result" (copy-tree emacsvox-notmuch-test--search-result))
            (setq second-point
                  (emacsvox-notmuch-test--insert-search-result
                   "Second result" '(:thread "two")))
            (goto-char second-point)
            (setq emacsvox-notmuch--tracked-search-process 'process)
            (add-hook
             'pre-command-hook
             #'emacsvox-notmuch--note-search-interaction nil t))
          (emacsvox-notmuch-test--with-fake-search-process
              ('process buffer properties 'exit 0)
            (with-current-buffer buffer
              (emacsvox-notmuch--note-search-interaction))
            (cl-letf
                (((symbol-function 'emacsvox-aural-submit)
                  (lambda (&rest _)
                    (ert-fail "Interacted search replayed message content")))
                 ((symbol-function 'emacsvox-aural-submit-notification)
                  (lambda (content &rest arguments)
                    (setq facts (copy-tree (plist-get arguments :facts)))
                    (setq events
                          (emacsvox-notmuch-test--notification-events
                           content arguments)))))
              (emacsvox--advice-notmuch-search-process-sentinel-after
               'process nil)))
          (should
           (equal
            events
            '((icon task-done) (notify "Search complete, 2 threads"))))
          (should
           (equal
            facts
            '(:role mail-view :mail-view-kind search
              :mail-action-kind search :events (refresh-completed))))
          (with-current-buffer buffer
            (should (= (point) second-point))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest emacsvox-notmuch-search-in-another-frame-keeps-results-private ()
  "A background frame gets only its generic completion on the original endpoint."
  (skip-unless (display-graphic-p))
  (let ((origin (selected-frame)) (other (make-frame)))
    (unwind-protect
        (save-window-excursion
          (select-frame-set-input-focus origin)
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (setq major-mode 'notmuch-search-mode)
            (emacsvox-notmuch-test--insert-search-result
             "Private subject" emacsvox-notmuch-test--search-result)
            (goto-char (point-min))
            (let* ((buffer (current-buffer))
                   (properties
                    `((,emacsvox-notmuch--search-process-property
                       . (:kind search :destination (,origin)))))
                   (emacsvox-notmuch--tracked-search-process 'process)
                   notices)
              (select-frame-set-input-focus other)
              (emacsvox-notmuch-test--with-fake-search-process
                  ('process buffer properties 'exit 0)
                (cl-letf (((symbol-function 'input-pending-p) #'ignore)
                          ((symbol-function 'emacsvox-aural-submit)
                           (lambda (&rest _) (ert-fail "Private result reached main speech")))
                          ((symbol-function 'emacsvox-aural-submit-notification)
                           (lambda (text &rest _) (push (list (selected-frame) text) notices))))
                  (emacsvox--advice-notmuch-search-process-filter-after 'process "")
                  (emacsvox-notmuch--finish-search-process 'process)))
              (should (equal notices (list (list origin "Search complete, 1 thread"))))
              (should (eq (selected-frame) other)))))
      (select-frame-set-input-focus origin)
      (delete-frame other))))

(ert-deftest emacsvox-notmuch-delayed-search-keeps-the-source-in-recent-feedback ()
  "Name the original search in Recent Feedback without speaking its query."
  (require 'emacsvox-test-speech)
  (require 'emacsvox-aural-recent-feedback)
  (save-window-excursion
    (with-temp-buffer
      (rename-buffer (generate-new-buffer-name "*notmuch-search-subject:Apricot*"))
      (let ((owner (current-buffer))
            (emacsvox-notmuch-search-completion-style 'summary)
            entry)
        (emacsvox-notmuch-test--insert-search-result
         "First result" (copy-tree emacsvox-notmuch-test--search-result))
        (dolist (protected '(nil t))
          (when protected
            (setq-local header-line-format (copy-sequence (buffer-name)))
            (let ((start (string-search "Apricot" header-line-format)))
              (put-text-property start (+ start 7) 'secret ?* header-line-format)))
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (pcase-let ((`(,wire (,plan) ,history ,log)
                         (emacsvox-test--command-output
                          (lambda ()
                            (interactive)
                            (emacsvox-notmuch--announce-search-complete
                             '(:kind search) owner)
                            (emacsvox-aural-flush-pending-deliveries tts-speaker-process)
                            (setq entry (cadr (emacsvox-aural-recent-feedback--entry
                                               (car emacsvox-aural-presentation-history))))))))
              (should (eq (window-buffer) (current-buffer)))
              (should (string-search "Search complete" wire))
              (should-not (string-search "Apricot" wire))
              (should (equal (aref entry 0) "Search complete, 1 thread"))
              (should (equal (aref entry 2)
                             (plist-get (emacsvox-aural-concrete-plan-context plan)
                                        :source-buffer-name)))
              (if protected
                  (should-not (string-search "Apricot" (concat history log (aref entry 2))))
                (should (equal (buffer-name owner) (aref entry 2)))))))))))

(ert-deftest emacsvox-notmuch-background-search-notification-is-generic ()
  "Background completion omits query and message metadata from notifications."
  (let ((buffer (generate-new-buffer " *emacsvox-notmuch-background-test*"))
        events)
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (emacsvox-notmuch-test--insert-search-result
             "First result" (copy-tree emacsvox-notmuch-test--search-result)))
          (cl-letf
              (((symbol-function 'emacsvox-notmuch--search-buffer-focused-p)
                (lambda (_buffer) nil))
               ((symbol-function 'emacsvox-aural-submit)
                (lambda (&rest _)
                  (ert-fail "Background completion used primary speech")))
               ((symbol-function 'emacsvox-aural-submit-notification)
                (lambda (content &rest arguments)
                  (setq events
                        (emacsvox-notmuch-test--notification-events
                         content arguments)))))
            (emacsvox-notmuch--announce-search-complete
             '(:kind search :interacted nil) buffer)))
      (when (buffer-live-p buffer) (kill-buffer buffer)))
    (should
     (equal
      events
      '((icon task-done) (notify "Search complete, 1 thread"))))))

(ert-deftest emacsvox-notmuch-poll-announces-progress-once-before-refresh ()
  "G speaks one ordered progress report.  Refresh has its own setting."
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (notmuch-search-mode)
      (let ((notmuch-poll-script "")
            (notmuch-buffer-refresh-function
             (lambda ()
               (interactive)
               (emacsvox-notmuch--announce-search-complete
                '(:kind refresh) (current-buffer)))))
        (dolist (case '((t nil nil summary) (t nil nil silent)
                        (nil nil nil summary) (t t nil summary)
                        (t nil "Polling mail" summary)))
          (pcase-let* ((`(,messages ,inhibited ,filter ,style) case)
                       (emacsvox-speak-messages messages)
                       (emacsvox-notmuch-search-completion-style style)
                       (inhibit-message inhibited)
                       (ems--message-filter (or filter "Unrelated text"))
                       (emacsvox-last-message nil)
                       (progress (and messages (not inhibited) (not filter)))
                       (count (eq style 'summary))
                       (`(,wire ,plans . ,_) (emacsvox-test--command-output (key-binding "G"))))
            (should (= (length plans) (+ (if progress 1 0) (if count 1 0))))
            (should-not (string-match-p "^s$" wire))
            (should-not (string-match-p "^q {.*done" wire))
            (should (eq progress (and (string-search "Polling mail" wire) t)))
            (should (eq count (and (string-search "Search refreshed" wire) t)))
            (when (and progress count)
              (should (< (string-search "Polling mail" wire)
                         (string-search "Search refreshed" wire))))
            (dolist (plan plans)
              (let ((facts (emacsvox-aural-concrete-plan-facts plan)))
                (should (eq (plist-get (emacsvox-aural-concrete-plan-context plan) :module)
                            'notmuch))
                (should (eq (plist-get facts :mail-view-kind) 'search))
                (should (eq (plist-get facts :mail-action-kind) 'refresh))
                (should (equal (plist-get facts :events)
                               (when (and count (eq plan (car (last plans))))
                                 '(refresh-completed))))))))))))

(ert-deftest emacsvox-notmuch-poll-preserves-other-messages-and-failure ()
  "An unavailable speaker must not prevent the poll or hide its error."
  (require 'emacsvox-advice)
  (with-temp-buffer
    (notmuch-search-mode)
    (let* ((notmuch-poll-script "test-poll")
           (emacsvox-speak-messages t)
           (ems--message-filter "Unrelated text")
           (inhibit-message nil)
           (notmuch-buffer-refresh-function
            (lambda () (interactive) (ert-fail "Refreshed after a failed poll")))
           progress reports
           (emacsvox--message-presenter
            (lambda (args _value) (push args reports))))
      (cl-letf (((symbol-function 'notmuch--call-process)
                 (lambda (&rest _)
                   (message "Poll script warning")
                   1))
                ((symbol-function 'emacsvox-notmuch--submit-text-feedback)
                 (lambda (_facts _occasion _icon text &rest _)
                   (setq progress text)
                   (error "No speaker"))))
        (let ((err (should-error (call-interactively (key-binding "G")))))
          (should (string-search "test-poll" (error-message-string err))))
        (should (equal progress "Polling mail"))
        (should (member '("Poll script warning") reports))))))

(ert-deftest emacsvox-notmuch-focused-refresh-uses-interruptible-main-speech ()
  "Refresh counts share navigation's lane without cutting off the current row."
  (dolist (style '(adaptive summary cue silent))
    (dolist (interacted '(nil t))
      (save-window-excursion
        (with-temp-buffer
          (set-window-buffer (selected-window) (current-buffer))
          (setq major-mode 'notmuch-search-mode)
          (emacsvox-notmuch-test--insert-search-result
           "First result" '(:thread "one"))
          (emacsvox-notmuch-test--insert-search-result
           "Second result" '(:thread "two"))
          (let ((emacsvox-notmuch-search-completion-style style)
                (original-point (point))
                submissions)
            (cl-letf
                (((symbol-function 'emacsvox-aural-submit)
                  (lambda (text &rest arguments)
                    (push (cons text arguments) submissions)))
                 ((symbol-function 'emacsvox-aural-submit-actions)
                  (lambda (&rest arguments)
                    (push (cons nil arguments) submissions)))
                 ((symbol-function 'emacsvox-aural-submit-notification)
                  (lambda (&rest _)
                    (ert-fail "Focused refresh used the notification stream"))))
              (emacsvox-notmuch--announce-search-complete
               (list :kind 'refresh :interacted interacted) (current-buffer)))
            (should (= (point) original-point))
            (if (eq style 'silent)
                (should-not submissions)
              (should (= (length submissions) 1))
              (should (equal (caar submissions)
                             (unless (eq style 'cue)
                               "Search refreshed, 2 threads")))
              (let ((arguments (cdar submissions)))
                (should (eq (plist-get arguments :occasion) 'notification))
                (should (eq (plist-get arguments :delivery-policy) 'ordered))
                (should (eq (plist-get arguments :interruption-policy) 'none))
                (should (equal (plist-get arguments :facts)
                               '(:role mail-view :mail-view-kind search
                                 :mail-action-kind refresh
                                 :events (refresh-completed))))))))))))

(ert-deftest emacsvox-notmuch-refresh-compiles-before-main-speech ()
  "Refresh completion passes semantic validation without changing speech lanes."
  (dolist (focused '(nil t))
    (save-window-excursion
      (with-temp-buffer
        (when focused
          (set-window-buffer (selected-window) (current-buffer)))
        (should (eq focused
                    (emacsvox-notmuch--search-buffer-focused-p (current-buffer))))
        (setq major-mode 'notmuch-search-mode)
        (let ((emacsvox-aural-user-rules nil)
              (emacsvox-aural-session-rules nil)
              (emacsvox-aural-buffer-rules nil)
              spoken submission)
          (cl-letf (((symbol-function 'tts-speak)
                     (lambda (text) (setq spoken text)))
                    ((symbol-function 'emacsvox-aural-submit-notification)
                     (lambda (&rest _) (ert-fail "Refresh changed speech lanes"))))
            (setq submission
                  (emacsvox-notmuch--search-completion-feedback
                   (current-buffer) 'refresh
                   (emacsvox-notmuch--search-completion-facts
                    'refresh 'refresh-completed)
                   'task-done "Search refreshed, 2 threads")))
          (should (equal (substring-no-properties spoken)
                         "Search refreshed, 2 threads"))
          (should (eq (emacsvox-aural-submission-lane submission) 'main))
          (should (eq (emacsvox-aural-submission-delivery-policy submission) 'ordered))
          (should (eq (emacsvox-aural-submission-interruption-policy submission) 'none))
          (should (emacsvox-aural-submission-plans submission)))))))

(ert-deftest emacsvox-notmuch-background-refresh-uses-interruptible-main-speech ()
  "An explicit refresh reports its final count without replaying a row."
  (let ((buffer (generate-new-buffer " *emacsvox-notmuch-refresh-test*"))
        (properties
         `((,emacsvox-notmuch--search-process-property
            . (:kind refresh :interacted nil :destination (,(selected-frame))))))
        events
        (submission-calls 0)
        submission-arguments)
    (unwind-protect
        (progn
          (with-current-buffer buffer
            (emacsvox-notmuch-test--insert-search-result
             "First result" '(:thread "one"))
            (emacsvox-notmuch-test--insert-search-result
             "Second result" '(:thread "two")))
          (emacsvox-notmuch-test--with-fake-search-process
              ('process buffer properties 'exit 0)
            (cl-letf
                (((symbol-function 'emacsvox-aural-submit)
                  (lambda (content &rest arguments)
                    (cl-incf submission-calls)
                    (setq submission-arguments arguments)
                    (apply (emacsvox-test--notmuch-submission-recorder
                            (lambda (event) (push event events)))
                           content arguments)))
                 ((symbol-function 'emacsvox-aural-submit-notification)
                  (lambda (&rest _)
                    (ert-fail "Background refresh used notifications"))))
              (emacsvox--advice-notmuch-search-process-sentinel-after
               'process nil))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))
    (should
     (equal
      (nreverse events)
      '((icon task-done) (speak "Search refreshed, 2 threads"))))
    (should (= submission-calls 1))
    (should (eq (plist-get submission-arguments :delivery-policy) 'ordered))
    (should (eq (plist-get submission-arguments :interruption-policy) 'none))
    (should
     (equal
      (plist-get submission-arguments :facts)
      '(:role mail-view :mail-view-kind search
        :mail-action-kind refresh :events (refresh-completed))))))

(ert-deftest emacsvox-notmuch-navigation-interrupts-background-refresh-on-main ()
  "A background refresh queues on main, then navigation stops only that lane."
  (let* ((main (make-pipe-process :name "notmuch-refresh-main" :buffer nil :noquery t))
         (notification (make-pipe-process :name "notmuch-refresh-notification"
                                          :buffer nil :noquery t))
         (tts-speaker-process main)
         (tts-notify-process notification)
         (emacsvox-use-icons nil)
         (emacsvox-aural-user-rules nil)
         (emacsvox-aural-session-rules nil)
         (emacsvox-aural-buffer-rules nil)
         writes interruptions)
    (unwind-protect
        (with-temp-buffer
          (setq major-mode 'notmuch-search-mode)
          (should-not (emacsvox-notmuch--search-buffer-focused-p (current-buffer)))
          (dolist (process (list main notification))
            (process-put process emacsvox-aural--structured-timeline-process-property 3)
            (process-put process tts--tracked-playback-completion-property t))
          (cl-letf (((symbol-function 'process-send-string)
                     (lambda (owner command) (push (list owner command) writes)))
                    ((symbol-function 'tts--interrupt-process)
                     (lambda (owner &optional notifications _preserved)
                       (push (list owner notifications) interruptions)))
                    ((symbol-function 'tts-voice-reset-code) (lambda () "")))
            (let ((submission
                   (emacsvox-notmuch--search-completion-feedback
                    (current-buffer) 'refresh
                    (emacsvox-notmuch--search-completion-facts
                     'refresh 'refresh-completed)
                    'task-done "Search refreshed, 2 threads")))
              (should (eq (emacsvox-aural-submission-lane submission) 'main)))
            (should-not interruptions)
            (should (= (length writes) 1))
            (should (eq (caar writes) main))
            (emacsvox-aural-submit "next row" :module 'notmuch :occasion 'navigation
                                  :facts '(:role message))
            (should (equal interruptions (list (list main nil))))
            (should (= (length writes) 2))
            (should (eq (caar writes) main))))
      (tts--cancel-process-tracked-dispatches main 'cancelled)
      (delete-process main)
      (delete-process notification))))

(ert-deftest emacsvox-notmuch-refresh-all-remains-silent ()
  "The command for silently refreshing every buffer tracks no process."
  (let ((buffer (generate-new-buffer " *emacsvox-notmuch-refresh-all-test*"))
        properties)
    (unwind-protect
        (with-current-buffer buffer
          (emacsvox-notmuch-test--with-fake-search-process
              ('process buffer properties 'run 0)
            (cl-letf
                (((symbol-function 'emacsvox-aural-submit-actions)
                  (lambda (&rest _)
                    (ert-fail "Global refresh produced feedback"))))
              (let ((ems--interactive-fn-name 'notmuch-search-refresh-view)
                    (this-command 'notmuch-refresh-all-buffers))
                (emacsvox--advice-notmuch-search-around #'ignore))))
          (should-not
           (alist-get emacsvox-notmuch--search-process-property properties))
          (should-not emacsvox-notmuch--tracked-search-process))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest emacsvox-notmuch-fast-search-completes-exactly-once ()
  "A sentinel that ran before advice marking still produces one completion."
  (let ((buffer (generate-new-buffer " *emacsvox-notmuch-fast-test*"))
        (properties
         `((,emacsvox-notmuch--search-sentinel-finished-property . t)))
        (emacsvox-notmuch-search-completion-style 'summary)
        events)
    (unwind-protect
        (with-current-buffer buffer
          (emacsvox-notmuch-test--insert-search-result
           "First result" '(:thread "one"))
          (emacsvox-notmuch-test--with-fake-search-process
              ('process buffer properties 'exit 0)
            (cl-letf
                (((symbol-function 'emacsvox-aural-submit-actions)
                  (lambda (&rest _)
                    (ert-fail "Completed search emitted a progress cue")))
                 ((symbol-function 'emacsvox-aural-submit-notification)
                  (lambda (content &rest arguments)
                    (setq events
                          (emacsvox-notmuch-test--notification-events
                           content arguments)))))
              (emacsvox-notmuch--track-search-process 'search)
              (emacsvox--advice-notmuch-search-process-sentinel-after
               'process nil)))
          (should-not
           (alist-get emacsvox-notmuch--search-process-property properties))
          (should-not emacsvox-notmuch--tracked-search-process)
          (should-not
           (memq #'emacsvox-notmuch--note-search-interaction
                 pre-command-hook)))
      (when (buffer-live-p buffer) (kill-buffer buffer)))
    (should
     (equal
      events
      '((icon task-done) (notify "Search complete, 1 thread"))))))

(ert-deftest emacsvox-notmuch-search-completion-cue-and-silent-styles ()
  "The concise completion styles emit exactly their configured output."
  (let ((buffer (generate-new-buffer " *emacsvox-notmuch-style-test*")))
    (unwind-protect
        (dolist (case '((cue ((icon task-done))) (silent nil)))
          (let ((emacsvox-notmuch-search-completion-style (car case))
                events)
            (cl-letf
                (((symbol-function 'emacsvox-notmuch--search-buffer-focused-p)
                  (lambda (_buffer) nil))
                 ((symbol-function 'emacsvox-aural-submit-notification)
                  (lambda (content &rest arguments)
                    (setq events
                          (emacsvox-notmuch-test--notification-events
                           content arguments)))))
              (emacsvox-notmuch--announce-search-complete
               '(:kind search :interacted nil) buffer))
            (should (equal events (nth 1 case)))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(ert-deftest emacsvox-notmuch-killed-search-owner-cancels-silently ()
  "Killing a real search owner produces no late failure notification."
  (let* ((owner
          (generate-new-buffer " *emacsvox-notmuch-cancelled-owner*"))
         (parse-buffer
          (generate-new-buffer " *emacsvox-notmuch-cancelled-parse*"))
         (emacs-program
          (expand-file-name invocation-name invocation-directory))
         process events)
    (unwind-protect
        (progn
          (setq process
                (make-process
                 :name "emacsvox-notmuch-cancelled-search"
                 :buffer owner
                 :command
                 (list emacs-program "-Q" "--batch" "--eval"
                       "(sleep-for 60)")
                 :connection-type 'pipe
                 :noquery t
                 :sentinel #'notmuch-start-notmuch-sentinel))
          (process-put process 'sub-sentinel #'notmuch-search-process-sentinel)
          (process-put process 'parse-buf parse-buffer)
          (process-put
           process emacsvox-notmuch--search-process-property
           (list :kind 'refresh :interacted nil :destination (cons (selected-frame) nil)))
          (with-current-buffer owner
            (setq-local emacsvox-notmuch--tracked-search-process process)
            (add-hook
             'pre-command-hook
             #'emacsvox-notmuch--note-search-interaction nil t))
          (should (process-live-p process))
          (cl-letf
              (((symbol-function 'emacsvox-aural-submit)
                (lambda (&rest arguments)
                  (push (cons 'submit arguments) events)))
               ((symbol-function 'emacsvox-aural-submit-actions)
                (lambda (&rest arguments)
                  (push (cons 'actions arguments) events)))
               ((symbol-function 'emacsvox-aural-submit-notification)
                (lambda (&rest arguments)
                  (push (cons 'notification arguments) events))))
            (should (kill-buffer owner))
            (let ((deadline (+ (float-time) 2.0)))
              ;; Process exit can precede delivery of its terminal sentinel.
              ;; Wait for that callback to clear tracking, including when the
              ;; process is already dead and has no remaining output.
              (while (and (process-get
                           process emacsvox-notmuch--search-process-property)
                          (< (float-time) deadline))
                (accept-process-output nil 0.05)))
            (should-not (buffer-live-p owner))
            (should-not (process-live-p process))
            (should (memq (process-status process) '(exit signal)))
            (should-not
             (process-get
              process emacsvox-notmuch--search-process-property))
            (should-not (buffer-live-p parse-buffer))
            (should-not events)
            ;; A duplicate terminal callback must remain silent too.
            (notmuch-start-notmuch-sentinel process "killed\n")
            (should-not events)))
      (when process
        (process-put
         process emacsvox-notmuch--search-process-property nil)
        (set-process-sentinel process #'ignore)
        (when (process-live-p process) (delete-process process)))
      (when (buffer-live-p owner) (kill-buffer owner))
      (when (buffer-live-p parse-buffer) (kill-buffer parse-buffer)))))

(ert-deftest emacsvox-notmuch-search-failure-omits-the-query ()
  "Notmuch logs the diagnostic.  Its second message must not replay the query."
  (require 'emacsvox-test-speech)
  (dolist (kind '(refresh search global))
    (ert-info ((symbol-name kind))
      (with-temp-buffer
        (notmuch-search-mode)
        (let* ((parse (generate-new-buffer " *search parser*"))
               (stderr (generate-new-buffer " *search error*"))
               (diagnostic "Invalid search date:PrivateAmber")
               (emacsvox-speak-messages t)
               (emacsvox-last-message nil)
               (emacsvox-notmuch-search-completion-style 'silent)
               (process
                (make-process
                 :name "test-search-error" :buffer (current-buffer)
                 :command (list (expand-file-name invocation-name invocation-directory)
                                "-Q" "--batch" "--eval" "(kill-emacs 1)")
                 :connection-type 'pipe :noquery t :sentinel #'ignore)))
          (unwind-protect
              (progn
                (with-current-buffer stderr (insert diagnostic))
                (process-put process 'parse-buf parse)
                (process-put process 'err-buffer stderr)
                (process-put process 'sub-sentinel #'notmuch-search-process-sentinel)
                (if (eq kind 'global)
                    (let ((this-command 'notmuch-refresh-all-buffers))
                      (emacsvox--advice-notmuch-search-around #'ignore))
                  (process-put process emacsvox-notmuch--search-process-property
                               (list :kind kind :destination (cons (selected-frame) nil))))
                (let ((deadline (+ (float-time) 10)))
                  (while (and (process-live-p process) (< (float-time) deadline))
                    (accept-process-output process 0.05)))
                (should (= 1 (process-exit-status process)))
                ;; Batch Emacs does not maintain an echo area.
                (cl-letf (((symbol-function 'current-message)
                           (if noninteractive (lambda () diagnostic)
                             (symbol-function 'current-message))))
                  (pcase-let ((`(,wire ,plans ,history ,log)
                               (emacsvox-test--command-output
                                (lambda ()
                                  (interactive)
                                  (notmuch-start-notmuch-sentinel process "failed")))))
                    (should-not (string-search "PrivateAmber" (concat wire history log)))
                    (if (eq kind 'global)
                        (should-not plans)
                      (should (string-search
                               (if (eq kind 'refresh) "Search refresh failed" "Search failed")
                               wire))
                      (should (= 1 (length plans)))
                      (let ((facts (emacsvox-aural-concrete-plan-facts (car plans))))
                        (should (equal '(refresh-failed) (plist-get facts :events)))))))
                (with-current-buffer "*Notmuch errors*"
                  (should (string-search diagnostic (buffer-string)))))
            (when (process-live-p process) (delete-process process))
            (when (buffer-live-p parse) (kill-buffer parse))
            (kill-buffer stderr)))))))

(ert-deftest emacsvox-notmuch-refresh-failure-uses-interruptible-main-speech ()
  "A failed live, undisplayed owner warns even when success is silent."
  (let ((buffer (generate-new-buffer " *emacsvox-notmuch-failure-test*"))
        (properties
         `((,emacsvox-notmuch--search-process-property
            . (:kind refresh :interacted nil :destination (,(selected-frame))))))
        (emacsvox-notmuch-search-completion-style 'silent)
        events facts submission-arguments)
    (unwind-protect
        (emacsvox-notmuch-test--with-fake-search-process
            ('process buffer properties 'signal 1)
          (should (buffer-live-p buffer))
          (should-not (get-buffer-window buffer t))
          (cl-letf
              (((symbol-function 'emacsvox-aural-submit)
                (lambda (content &rest arguments)
                  (setq submission-arguments arguments)
                  (setq facts (copy-tree (plist-get arguments :facts)))
                  (apply (emacsvox-test--notmuch-submission-recorder
                          (lambda (event) (push event events)))
                         content arguments)))
               ((symbol-function 'emacsvox-aural-submit-notification)
                (lambda (&rest _)
                  (ert-fail "Refresh failure used notifications"))))
            (emacsvox--advice-notmuch-search-process-sentinel-after
             'process nil)))
      (when (buffer-live-p buffer) (kill-buffer buffer)))
    (should
     (equal
      (nreverse events)
      '((icon warn-user) (speak "Search refresh failed"))))
    (should (eq (plist-get submission-arguments :delivery-policy) 'ordered))
    (should (eq (plist-get submission-arguments :interruption-policy) 'none))
    (should
     (equal
      facts
      '(:role mail-view :mail-view-kind search
        :mail-action-kind refresh :events (refresh-failed))))
    (should-not
     (alist-get emacsvox-notmuch--search-process-property properties))))

(ert-deftest emacsvox-notmuch-quoted-mail-uses-plain-and-html-depths ()
  "Plain replies and nested block quotations use the same presentation."
  (dolist (part '((:id 1 :content-type "text/plain"
                   :content "Before\n> First\n> > Second\n>>> Third\n> Outer\nAfter\n")
                  (:id 1 :content-type "text/html"
                   :content "<p>Before</p><blockquote>First<blockquote>Second<blockquote>Third</blockquote></blockquote>Outer</blockquote><p>After</p>")))
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (notmuch-show-mode)
        (let ((notmuch-wash-citation-lines-prefix 10))
          (emacsvox-notmuch-test--insert-quote-mail "example" (list part)))
        (dolist (case '(("Before") ("First" 1 bolden-medium) ("Second" 2 lighten)
                        ("Third" 3 lighten-extra) ("Outer" 1 bolden-medium) ("After")))
          (ert-info ((format "%s %s" (plist-get part :content-type) (car case)))
            (emacsvox-notmuch-test--find-text (car case))
            (let* ((text (emacsvox-aural-prepare-text
                          (emacsvox-aural-source-substring (point) (+ (point) (length (car case))))
                          '(:role message-part :message-part-kind page)
                          (emacsvox-aural-capture-context 'notmuch 'navigation)))
                   (plan (get-text-property 0 emacsvox-aural-concrete-plan-property text))
                   (facts (emacsvox-aural-concrete-plan-facts plan)))
              (should (equal (car case) text))
              (should (equal (plist-get facts :level) (cadr case)))
              (if (cadr case)
                  (progn
                    (should (eq (plist-get facts :message-part-kind) 'quotation))
                    (should (eq (emacsvox-aural-concrete-content-voice-request
                                 (emacsvox-aural-concrete-plan-content plan)) (nth 2 case))))
                (should (eq (plist-get facts :message-part-kind) 'page))))))))))

(ert-deftest emacsvox-notmuch-hello-search-respects-field-protection ()
  "Read a visible query on Tab and keep marked words out of records."
  (save-window-excursion
    (dolist (kind '(widget overlay text whole ordinary))
      (ert-info ((format "Query type %s" kind))
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (notmuch-hello-mode)
          (let* ((inhibit-read-only t)
                 (query "Red SampleQuery Jam")
                 (visible (if (eq kind 'widget) "hidden value" query))
                 (expected (pcase kind
                             ('ordinary query)
                             ('widget "hidden value")
                             ('whole "hidden password")
                             (_ "Red hidden password Jam")))
                 (tts-speaker-process (make-pipe-process :name "hello" :noquery t))
                 (tts-notify-process tts-speaker-process)
                 (tts-quiet nil) (tts-program "log-null") (emacsvox-use-icons nil)
                 (emacsvox-speak-messages t)
                 (emacsvox-aural-presentation-history nil)
                 (emacsvox-aural-presentation-history-limit 10)
                 (emacsvox-aural-diagnostic-log-file (make-temp-file "hello-test"))
                 packets)
            (unwind-protect
                (progn
                  (insert "Search: ")
                  (let ((field (widget-create 'editable-field
                                              :secret (and (eq kind 'widget) ?*)
                                              :action #'notmuch-hello-search query)))
                    (notmuch-hello-insert-buttons
                     '((:name "Review" :query "tag:x" :count 2)))
                    (widget-setup)
                    (let ((start (widget-field-start field))
                          (end (widget-field-end field)))
                      (pcase kind
                        ('whole (put-text-property start end 'secret ?*))
                        ('text (put-text-property (+ start 4) (- end 4) 'secret ?*))
                        ('overlay (overlay-put (make-overlay (+ start 4) (- end 4))
                                               'secret ?*))))
                    (goto-char (point-min))
                    (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                              ((symbol-function 'tts--protocol-queue-text)
                               (lambda (text) (push text packets))))
                      (dolist (key '("TAB" "TAB" "<backtab>"))
                        (setq packets nil)
                        (call-interactively (key-binding (kbd key)))
                        (emacsvox-aural-flush-pending-deliveries tts-speaker-process)
                        (should (equal (apply #'concat (nreverse packets))
                                       (if (eq (widget-at (point)) field)
                                           (concat "Search field, " visible)
                                         "Review, 2 messages")))))
                    (should (eq (widget-at (point)) field))
                    (should (equal (widget-value field) query)))
                  (let ((history (prin1-to-string emacsvox-aural-presentation-history))
                        (log (with-temp-buffer
                               (insert-file-contents emacsvox-aural-diagnostic-log-file)
                               (buffer-string))))
                    (dolist (output (list history log))
                      (should (string-search expected output))
                      (unless (eq kind 'ordinary)
                        (should-not (string-search "SampleQuery" output))))))
              (delete-process tts-speaker-process)
              (delete-file emacsvox-aural-diagnostic-log-file))))))))

(ert-deftest emacsvox-notmuch-archive-at-search-end ()
  "Archive the last result and report the boundary once, with the outcome."
  (require 'emacsvox-advice)
  (dolist (key '("a" "A" "SPC"))
    (ert-info (key)
      (save-window-excursion
        (let ((search (generate-new-buffer " *Archive search*"))
              (show (generate-new-buffer " *Archive thread*"))
              (notmuch-show-mark-read-tags nil)
              (notmuch-archive-tags '("-unread"))
              (emacsvox-speak-messages nil)
              notices spoken changes)
          (unwind-protect
              (progn
                (switch-to-buffer search)
                (notmuch-search-mode)
                (let ((inhibit-read-only t))
                  (emacsvox-notmuch-test--insert-search-result
                   "Only result" '(:thread "only" :subject "Apricots"))
                  (insert "End of search results.\n")
                  (goto-char (point-min)))
                (switch-to-buffer show)
                (notmuch-show-mode)
                (setq-local notmuch-show-parent-buffer search)
                (emacsvox-notmuch-test--insert-quote-mail
                 "Only message" '((:id 1 :content-type "text/plain" :content "Last line")))
                (goto-char (if (equal key "SPC") (point-max) (point-min)))
                (let ((emacsvox--message-presenter
                       (lambda (args _result) (push (car args) notices) nil)))
                  (cl-letf (((symbol-function 'notmuch-tag)
                             (lambda (_query tags &rest _)
                               (push tags changes)
                               (message "Archive hook ran")))
                            ((symbol-function 'tts-speak)
                             (lambda (text) (push text spoken))))
                    (call-interactively (key-binding (kbd key)))))
                (should (eq search (current-buffer)))
                (should-not (notmuch-search-get-result))
                (should (equal changes '(("-unread"))))
                (should (equal spoken (list (concat (if (equal key "a")
                                                        "Archived message"
                                                      "Archived thread")
                                                    "\nEnd of search results"))))
                (should (member "Archive hook ran" notices))
                (should-not (member "End of search results." notices)))
            (when (buffer-live-p show) (kill-buffer show))
            (when (buffer-live-p search) (kill-buffer search))))))))

(ert-deftest emacsvox-notmuch-thread-navigation-reports-the-destination ()
  "Read the actual thread, search result or search boundary after leaving Show."
  (dolist (key '("n" "N" "M-n" "M-p" next-thread))
    (dolist (last '(nil t))
      (ert-info ((format "%s, last %S" key last))
        (save-window-excursion
          (let ((search (generate-new-buffer " *Search results*"))
                (show (generate-new-buffer " *Thread*"))
                (notmuch-show-mark-read-tags nil)
                (emacsvox-notmuch-search-result-fields '(subject))
                (emacsvox-use-icons t)
                opened spoken)
            (unwind-protect
                (progn
                  (switch-to-buffer search)
                  (notmuch-search-mode)
                  (let ((inhibit-read-only t))
                    (emacsvox-notmuch-test--insert-search-result
                     "First result" '(:thread "first" :subject "Clouds"))
                    (let ((start (emacsvox-notmuch-test--insert-search-result
                                  "Last result" '(:thread "last" :subject "Sunshine"))))
                      (insert "End of search results.\n")
                      (goto-char (if last start (point-min)))))
                  (switch-to-buffer show)
                  (notmuch-show-mode)
                  (setq-local notmuch-show-parent-buffer search)
                  (emacsvox-notmuch-test--insert-quote-mail
                   "Only message" '((:id 1 :content-type "text/plain" :content "Hello world")))
                  (emacsvox-notmuch-test--find-text "Hello")
                  (let ((current-prefix-arg (and (member key '("n" "N")) '(4)))
                        (msg '(:id "new" :match t :tags ("inbox") :date_relative "today"
                               :headers (:From "Reader" :Subject "Destination")
                               :body ((:id 1 :content-type "text/plain" :content "Body text")))))
                    (cl-letf (((symbol-function 'notmuch--run-show)
                               (lambda (&rest _) (list (list (list msg)))))
                              ((symbol-function 'tts-speak)
                               (lambda (text) (push text spoken))))
                      (call-interactively
                       (if (eq key 'next-thread)
                           #'notmuch-show-next-thread
                         (key-binding (kbd key))))))
                  (when (eq major-mode 'notmuch-show-mode)
                    (setq opened (current-buffer)))
                  (should (= (length spoken) 1))
                  (let* ((plan (emacsvox-aural-concrete-plan-at 0 (car spoken)))
                         (context (emacsvox-aural-concrete-plan-context plan))
                         (facts (emacsvox-aural-concrete-plan-facts plan)))
                    (should (eq (plist-get context :module) 'notmuch))
                    (if (or (and (equal key "M-n") (not last))
                            (and (equal key "M-p") last))
                        (progn
                          (should opened)
                          (should (equal (notmuch-show-get-message-id) "id:new"))
                          (should (string-search "Body text" (car spoken)))
                          (should (equal (plist-get facts :events) '(message-opened)))
                          (should (eq (plist-get context :occasion) 'state-change)))
                      (should (eq (current-buffer) search))
                      (should (eq (plist-get context :occasion) 'navigation))
                      (let ((boundary (or last (equal key "M-p"))))
                        (should (equal (plist-get (notmuch-search-get-result) :thread)
                                       (cond (last nil) (boundary "first") (t "last"))))
                        (should (equal (car spoken)
                                       (cond (last "End of search results")
                                             (boundary "Beginning of search results")
                                             (t "Sunshine"))))
                        (should (equal (plist-get facts :events)
                                       (if boundary '(operation-failed) '(focus-entered))))
                        (when boundary
                          (should (eq (plist-get facts :mail-view-kind) 'search)))))))
              (when (buffer-live-p opened) (kill-buffer opened))
              (when (buffer-live-p show) (kill-buffer show))
              (when (buffer-live-p search) (kill-buffer search)))))))))

(provide 'emacsvox-notmuch-tests)
;;; emacsvox-notmuch-tests.el ends here

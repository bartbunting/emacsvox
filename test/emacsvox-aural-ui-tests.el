;;; emacsvox-aural-ui-tests.el --- Shared aural interface tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Test common interface identity, spoken navigation, and refresh preservation.

;;; Code:

(require 'ert)
(require 'emacsvox-aural-ui)

(ert-deftest emacsvox-aural-ui-choice-search-is-literal-and-local ()
  "Find inner words and literal punctuation without changing completion policy."
  (let ((completion-ignore-case nil)
        (completion-styles '(basic))
        (completion-category-overrides '((voice (styles basic))))
        (completion-category-defaults '((voice (styles basic)))))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt choices &rest _)
                 (dolist (case '(("IGITTE" "Brigitte [French]")
                                 ("[" "Brigitte [French]")
                                 ("*" "Star * voice")
                                 ("voice" "Star * voice" "Other voice")))
                   (let ((matches (completion-all-completions
                                   (car case) choices nil (length (car case)))))
                     (when matches (setcdr (last matches) nil))
                     (should (equal matches (cdr case)))))
                 (should (equal (completion-try-completion "voice" choices nil 5)
                                '("voice" . 5)))
                 "bRIGITTE [fRENCH]")))
      (should (equal
               (emacsvox-aural-ui--read-choice
                "Voice: " '("Brigitte [French]" "Star * voice" "Other voice"))
               "Brigitte [French]")))
    (should-not completion-ignore-case)
    (should (equal completion-styles '(basic)))
    (should (equal completion-category-overrides '((voice (styles basic)))))
    (should (equal completion-category-defaults '((voice (styles basic)))))))

(defvar-local emacsvox-test-aural-ui-entries nil)

(ert-deftest emacsvox-aural-ui-choice-search-preserves-case-distinct-identities ()
  "An exact selection wins; ambiguous casing cannot silently select another ID."
  (dolist (answer '("Voice [id]" "Voice [ID]" "VOICE [Id]"))
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) answer)))
      (if (equal answer "VOICE [Id]")
          (should-error (emacsvox-aural-ui--read-choice
                         "Voice: " '("Voice [id]" "Voice [ID]")) :type 'user-error)
        (should (equal (emacsvox-aural-ui--read-choice
                        "Voice: " '("Voice [id]" "Voice [ID]")) answer))))))

(defun emacsvox-test-aural-ui--populate ()
  "Populate a test interface from `emacsvox-test-aural-ui-entries'."
  (setq tabulated-list-entries
        (copy-tree emacsvox-test-aural-ui-entries)))

(define-derived-mode emacsvox-test-aural-ui-mode
    emacsvox-aural-tabulated-mode
  "Test-Aural-UI"
  "Test mode for the common aural tabulated interface."
  (emacsvox-aural-ui-configure-tabulated
   "test rows" nil #'emacsvox-test-aural-ui--populate)
  (setq tabulated-list-format
        [("Name" 16 nil)
         ("Value" 16 nil)])
  (setq tabulated-list-padding 1)
  (tabulated-list-init-header))

(ert-deftest emacsvox-aural-ui-registers-new-interface-modes ()
  "Interface recognition should not require a central mode-name list."
  (with-temp-buffer
    (emacsvox-aural-interface-mode)
    (should (emacsvox-aural-ui-interface-buffer-p))
    (should emacsvox-aural-ui-interface-buffer))
  (with-temp-buffer
    (emacsvox-test-aural-ui-mode)
    (should (emacsvox-aural-ui-interface-buffer-p)))
  (with-temp-buffer
    (special-mode)
    (should-not (emacsvox-aural-ui-interface-buffer-p))))

(ert-deftest emacsvox-aural-ui-open-announces-semantic-interface-event ()
  "Opening an interface combines its semantic event with one announcement."
  (let ((noninteractive nil)
        displayed
        events)
    (cl-letf
        (((symbol-function 'pop-to-buffer)
          (lambda (buffer)
            (setq displayed buffer)
            'selected-window))
         ((symbol-function 'emacsvox-aural-capture-context)
          (lambda (module occasion)
            (list :module module :occasion occasion)))
         ((symbol-function 'tts-speak)
          (lambda (text)
            (push
             (list
              (get-text-property 0 'emacsvox-aural-facts text)
              (copy-tree emacsvox-aural-submission-context)
              emacsvox-aural-submission-module
              emacsvox-aural-submission-occasion)
             events))))
      (should
       (eq
        (emacsvox-aural-ui-pop-to-buffer "*Aural Test*")
        'selected-window)))
    (should (equal displayed "*Aural Test*"))
    (should
     (equal
      events
      '(((:role aural-interface :events (aural-interface-opened))
         (:module aural-tools :occasion state-change)
         aural-tools
         state-change))))))

(ert-deftest emacsvox-aural-ui-open-remains-silent-in-batch-sessions ()
  "Programmatic batch interface setup does not attempt audio output."
  (let ((noninteractive t))
    (cl-letf
        (((symbol-function 'pop-to-buffer) (lambda (_) 'selected-window))
         ((symbol-function 'emacsvox-icon)
          (lambda (&rest _)
            (ert-fail "Batch interface opening must remain silent"))))
      (should
       (eq
        (emacsvox-aural-ui-pop-to-buffer "*Aural Test*")
       'selected-window)))))

(ert-deftest emacsvox-aural-ui-expansion-presents-control-metadata ()
  "Expansion sends one annotated utterance, without a separate interruptible cue."
  (with-temp-buffer
    (let* ((events nil)
          (emacsvox-aural-ui-speech-function
           (lambda (text) (push (list 'speech text) events))))
      (cl-letf (((symbol-function 'emacsvox-icon)
                 (lambda (&rest _) (ert-fail "Cue must be part of the speech plan"))))
        (emacsvox-aural-ui--announce-expansion t)
        (emacsvox-aural-ui--announce-expansion nil)
        (emacsvox-aural-ui--announce-expansion nil "Content voice"))
      (setq events (nreverse events))
      (should (equal events '((speech "Section") (speech "Section") (speech "Content voice"))))
      (should (equal (mapcar (lambda (event)
                              (plist-get (get-text-property 0 'emacsvox-aural-facts (cadr event))
                                         :visibility)) events)
                     '(expanded folded folded))))))

(ert-deftest emacsvox-aural-ui-feedback-preserves-annotated-content ()
  "Adding lifecycle feedback preserves each part's facts and rendered voice."
  (let* ((first (propertize "Settings. " 'emacsvox-aural-facts '(:role heading)))
         (second (propertize "Author" 'emacsvox-aural-facts '(:role field :field-kind authors)
                             'personality 'lighten))
         (original (concat first second))
         (result (emacsvox-aural-ui--feedback-text
                  original 'open-object 'aural-interface-opened)))
    (should (equal result original))
    (should (eq (plist-get (get-text-property 0 'emacsvox-aural-facts result) :role) 'heading))
    (should (eq (plist-get (get-text-property (length first) 'emacsvox-aural-facts result)
                          :field-kind) 'authors))
    (should (eq (get-text-property (length first) 'personality result) 'lighten))
    (should-not (get-text-property 0 'auditory-icon original))
    (should-not (plist-get (get-text-property 0 'emacsvox-aural-facts original) :events)))
  (let ((specific (propertize "Enabled" 'auditory-icon 'on)))
    (should (eq (get-text-property 0 'auditory-icon
                                  (emacsvox-aural-ui--feedback-text specific 'button))
                'on))))

(ert-deftest emacsvox-aural-ui-common-tabulated-bindings-are-consistent ()
  "All conventional row keys should use the spoken navigation commands."
  (with-temp-buffer
    (emacsvox-test-aural-ui-mode)
    (dolist (key '("n" "C-n" "<down>"))
      (should
       (eq (key-binding (kbd key))
           #'emacsvox-aural-ui-next-row)))
    (dolist (key '("p" "C-p" "<up>"))
      (should
       (eq (key-binding (kbd key))
           #'emacsvox-aural-ui-previous-row)))
    (should
     (eq (key-binding (kbd "<right>"))
         #'emacsvox-aural-ui-next-column))
    (should
     (eq (key-binding (kbd "<left>"))
         #'emacsvox-aural-ui-previous-column))
    (should
     (eq (key-binding (kbd "SPC"))
         #'emacsvox-aural-ui-speak-current-row))
    (should
     (eq (key-binding (kbd "q"))
         #'emacsvox-aural-quit))))

(ert-deftest emacsvox-aural-ui-graphical-quit-identifies-the-destination-once ()
  "Read the name once and keep a distinct header, without the mode line."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-speak-status)
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (delete-other-windows)
    (let ((source (generate-new-buffer "PublicDraft"))
          (view (generate-new-buffer "Example settings"))
          (emacsvox-aural-ui--inhibit-opening-feedback t))
      (unwind-protect
          (progn
            (switch-to-buffer source)
            (setq-local mode-line-format "Full status")
            (with-current-buffer view (emacsvox-aural-interface-mode))
            (dolist (header '(nil " " "%b" "Inbox" "%b | Inbox" "Inbox %b | %b"))
              (setq-local header-line-format header)
              (emacsvox-aural-ui-pop-to-buffer view)
              (pcase-let* ((`(,wire ,plans . ,_)
                            (emacsvox-test--command-output (key-binding (kbd "q"))))
                           (detail (and header (string-search "Inbox" header))))
                (should (eq source (current-buffer)))
                (should-not (string-search "Full status" wire))
                (should (= 2 (length (split-string wire "PublicDraft"))))
                (should (= 2 (length (split-string wire "/close-object\\."))))
                (should (< (string-search "/close-object." wire)
                           (string-search "PublicDraft" wire)))
                (should (= (if detail 2 1) (length (split-string wire "Inbox"))))
                (when detail
                  (should (< (string-search "PublicDraft" wire) (string-search "Inbox" wire)))
                  (should (cl-find 'destination-header plans
                                   :key #'emacsvox-aural-concrete-plan-object-id))))))
        (kill-buffer view)
        (kill-buffer source)))))

(ert-deftest emacsvox-aural-ui-graphical-quit-keeps-protected-titles-private ()
  "Keep the protected name out of settings and Help returns, including replay."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-speak-status)
  (require 'emacsvox-test-speech)
  (dolist (help '(nil t))
    (save-window-excursion
      (delete-other-windows)
      (let* ((source (generate-new-buffer "PrivateDraft"))
             (emacsvox-aural-ui--inhibit-opening-feedback t)
             (name (buffer-name source))
             (emacsvox-aural-history-record-interface-presentations t)
             (help-window-select t)
             view)
        (unwind-protect
            (progn
              (switch-to-buffer source)
              (when help (emacsvox-aural-interface-mode))
              (setq-local header-line-format `((:propertize ,name secret t) " Scope"))
              (if help
                  (progn
                    (setq view (emacsvox-aural-ui-display-help (lambda () (princ "Help text"))))
                    (select-window (get-buffer-window view)))
                (setq view (generate-new-buffer "Example settings"))
                (with-current-buffer view
                  (emacsvox-aural-interface-mode)
                  (setq-local emacsvox-aural-ui-dismiss-warning-function
                              (lambda () "Unsaved changes")))
                (emacsvox-aural-ui-pop-to-buffer view))
              (let ((command (key-binding (kbd "q"))))
                (should (eq command (if help 'emacsvox-aural-ui-help-quit 'emacsvox-aural-quit)))
                (pcase-let ((`(,wire ,plans ,history ,log)
                             (emacsvox-test--command-output command)))
                  (should (eq source (current-buffer)))
                  (should (string-search "Scope" history))
                  (dolist (text (list wire history log))
                    (should-not (string-search name text)))
                  (should (= 2 (length (split-string wire "hidden password"))))
                  (should (= 2 (length (split-string wire "/close-object\\."))))
                  (should (string-search "Scope" wire))
                  (unless help (should (string-search "Unsaved changes" wire)))
                  (should (memq 'aural-interface-closed
                                (plist-get (emacsvox-aural-concrete-plan-facts (car plans))
                                           :events))))))
          (when (buffer-live-p view) (kill-buffer view))
          (kill-buffer source))))))

(ert-deftest emacsvox-aural-ui-help-quit-restores-exact-origin ()
  "Aural Help ignores stale window history and restores its invoking row."
  (save-window-excursion
    (let ((origin (generate-new-buffer " *Aural Help Origin*"))
          (home (generate-new-buffer " *Aural Help Wrong Return*")))
      (unwind-protect
          (let ((window (selected-window)))
            (switch-to-buffer origin)
            (insert "first\nsecond\nthird\n")
            (goto-char (point-min))
            (forward-line 1)
            (let ((origin-position (point)))
              (cl-letf
                  (((symbol-function 'emacsvox-speak-help)
                    (lambda ()
                      (pop-to-buffer (help-buffer))))
                   ((symbol-function 'quit-window)
                    (lambda (&optional _kill _window)
                      (set-window-buffer (selected-window) home)))
                   ((symbol-function 'emacsvox-icon) #'ignore)
                   ((symbol-function 'emacsvox-speak-mode-line) #'ignore)
                   ((symbol-function 'tts-speak) #'ignore))
                (emacsvox-aural-ui-with-help-window
                  (princ "Aural help contents"))
                (emacsvox-speak-help)
                (should (eq (current-buffer) (get-buffer (help-buffer))))
                (should
                 (eq (key-binding (kbd "q"))
                     #'emacsvox-aural-ui-help-quit))
                (call-interactively #'emacsvox-aural-ui-help-quit))
              (should (= (point) origin-position)))
            (should (eq (window-buffer window) origin))
            (should (= (window-point window)
                       (with-current-buffer origin (point)))))
        (when (get-buffer "*Help*")
          (kill-buffer "*Help*"))
        (kill-buffer origin)
        (kill-buffer home)))))

(ert-deftest emacsvox-aural-ui-movement-preserves-column-and-runs-callbacks ()
  "Spoken row movement should preserve columns and run configured callbacks."
  (with-temp-buffer
    (emacsvox-test-aural-ui-mode)
    (setq emacsvox-test-aural-ui-entries
          '((first ["First" "one"])
            (second ["Second" "two"])))
    (emacsvox-aural-ui-refresh-tabulated
     #'emacsvox-test-aural-ui--populate)
    (let ((emacsvox-aural-ui-speech-function #'ignore) spoken moved)
      (setq-local
       emacsvox-aural-ui-move-speaker
       (lambda () (push (tabulated-list-get-id) spoken)))
      (setq-local
       emacsvox-aural-ui-after-move-function
       (lambda () (push (tabulated-list-get-id) moved)))
      (emacsvox-aural-ui-goto-tabulated-column 1)
      (emacsvox-aural-ui-next-row)
      (should (eq (tabulated-list-get-id) 'second))
      (should (= (emacsvox-aural-ui-tabulated-column-index) 1))
      (should-not spoken)
      (emacsvox-aural-ui-goto-tabulated-column 0)
      (emacsvox-aural-ui-previous-row)
      (should (equal spoken '(first)))
      (should (equal moved '(first second))))))

(ert-deftest emacsvox-aural-ui-cell-order-follows-movement-direction ()
  "Rows speak value first while columns and explicit cells speak title first."
  (with-temp-buffer
    (emacsvox-test-aural-ui-mode)
    (setq emacsvox-test-aural-ui-entries
          '((first ["First" "one"])
            (second ["Second" "two"])))
    (emacsvox-aural-ui-refresh-tabulated
     #'emacsvox-test-aural-ui--populate)
    (let (spoken)
      (cl-letf
          (((symbol-function 'tts-speak)
            (lambda (text) (push text spoken)))
           ((symbol-function 'emacsvox-icon) #'ignore))
        (emacsvox-aural-ui-next-row)
        (emacsvox-aural-ui-next-column)
        (emacsvox-aural-ui-speak-current-cell)
        (emacsvox-aural-ui-previous-row))
      (should
       (equal
        (nreverse spoken)
        '("Second, Name"
          "Value, two"
          "Value, two"
          "one, Value"))))))

(ert-deftest emacsvox-aural-ui-supports-buffer-local-speech-renderers ()
  "Shared feedback can use a renderer confined to one interface buffer."
  (with-temp-buffer
    (emacsvox-test-aural-ui-mode)
    (let (spoken)
      (setq-local emacsvox-aural-ui-speech-function
                  (lambda (text) (push text spoken)))
      (cl-letf (((symbol-function 'tts-speak)
                 (lambda (_) (ert-fail "Used global speech")))
                ((symbol-function 'emacsvox-icon) #'ignore))
        (emacsvox-aural-ui-speak "Local feedback")
        (emacsvox-aural-ui-announce-boundary "Top of list."))
      (should (equal (nreverse spoken)
                     '("Local feedback" "Top of list."))))))

(ert-deftest emacsvox-aural-ui-refresh-preserves-compound-row-and-window-point ()
  "Refresh should preserve an equal row ID, column, and visible window point."
  (save-window-excursion
    (with-temp-buffer
      (emacsvox-test-aural-ui-mode)
      (setq emacsvox-test-aural-ui-entries
            '((first ["First" "one"])
              ((group . item) ["Grouped" "two"])
              (last ["Last" "three"])))
      (emacsvox-aural-ui-refresh-tabulated
       #'emacsvox-test-aural-ui--populate)
      (set-window-buffer (selected-window) (current-buffer))
      (emacsvox-aural-ui-goto-row '(group . item))
      (emacsvox-aural-ui-goto-tabulated-column 1)
      (setq emacsvox-test-aural-ui-entries
            '((last ["Last" "three"])
              ((group . item) ["Grouped again" "changed"])
              (first ["First" "one"])))
      (emacsvox-aural-ui-refresh-tabulated
       #'emacsvox-test-aural-ui--populate)
      (should (equal (tabulated-list-get-id) '(group . item)))
      (should (= (emacsvox-aural-ui-tabulated-column-index) 1))
      (should (= (window-point (selected-window)) (point))))))

(ert-deftest emacsvox-aural-ui-boundary-keeps-row-and-announces-list ()
  "Moving beyond the list should retain point and announce the named boundary."
  (with-temp-buffer
    (emacsvox-test-aural-ui-mode)
    (setq emacsvox-test-aural-ui-entries
          '((only ["Only" "value"])))
    (emacsvox-aural-ui-refresh-tabulated
     #'emacsvox-test-aural-ui--populate)
    (let (spoken icons)
      (cl-letf (((symbol-function 'tts-speak)
                 (lambda (text) (push text spoken)))
                ((symbol-function 'emacsvox-icon)
                 (lambda (icon) (push icon icons))))
        (let ((position (point)))
          (should-not (emacsvox-aural-ui-next-row))
          (should (= (point) position))))
      (should (equal spoken '("Bottom of test rows.")))
      (should-not icons)
      (should (eq (get-text-property 0 'auditory-icon (car spoken)) 'warn-user)))))

(ert-deftest emacsvox-aural-ui-settings-movement-speaks-name-and-state ()
  "Moving vertically speaks the selected cell even with a custom row speaker."
  (with-temp-buffer
    (emacsvox-test-aural-ui-mode)
    (setq tabulated-list-format [("Name" 16 nil) ("Status" 16 nil)]
          emacsvox-test-aural-ui-entries
          '((first ["First" "on"]) (second ["Second" "off"]))
          emacsvox-aural-ui-move-speaker #'emacsvox-aural-ui-speak-name-and-state)
    (emacsvox-aural-ui-refresh-tabulated #'emacsvox-test-aural-ui--populate)
    (emacsvox-aural-ui-goto-tabulated-column 1)
    (let (spoken)
      (setq emacsvox-aural-ui-speech-function (lambda (text) (push text spoken)))
      (emacsvox-aural-ui-next-row)
      (should (equal spoken '("off, Status")))
      (should (= (emacsvox-aural-ui-tabulated-column-index) 1)))))

(ert-deftest emacsvox-aural-ui-actions-follow-effective-bindings-and-filter ()
  "Named actions honor shadowed bindings and row-specific applicability."
  (with-temp-buffer
    (emacsvox-test-aural-ui-mode)
    (use-local-map (copy-keymap (current-local-map)))
    (local-set-key (kbd "P") #'emacsvox-aural-ui-speak-current-row)
    (local-set-key (kbd "N") #'emacsvox-aural-ui-refresh)
    (should (eq (key-binding (kbd "C-c C-a")) #'emacsvox-aural-ui-actions))
    (should (eq (key-binding (kbd "S")) #'emacsvox-aural-ui-stop-preview))
    (let ((actions (mapcar #'cdr (emacsvox-aural-ui-action-candidates))))
      (should (memq 'emacsvox-aural-ui-refresh actions))
      (should-not (memq 'emacsvox-aural-ui-speak-current-row actions))
      (should-not (memq 'emacsvox-aural-ui-next-row actions)))
    (setq emacsvox-aural-ui-action-filter
          (lambda (command) (not (eq command 'emacsvox-aural-ui-refresh))))
    (should-not (memq 'emacsvox-aural-ui-refresh
                      (mapcar #'cdr (emacsvox-aural-ui-action-candidates))))))

(ert-deftest emacsvox-aural-ui-preview-follows-the-highlighted-voice ()
  "C-c C-p auditions the exact highlighted or typed choice without accepting it."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (let ((choices '(("Test [local/id]" . one) ("Test [local/ID]" . two)
                     ("Other voice" . three)))
          (completion-auto-select nil)
          (minibuffer-completion-auto-choose nil)
          (completing-read-function #'completing-read-default))
      (dolist (input '(nil "Test [local/ID]" "Other" "TEST [Local/Id]"))
        (ert-info ((format "Typed %S" input))
          (let ((unread-command-events nil)
                (minibuffer-local-must-match-map (copy-keymap minibuffer-local-must-match-map))
                heard)
            (define-key minibuffer-local-must-match-map [f5]
                        (lambda ()
                          (interactive)
                          (if input (insert input)
                            (minibuffer-completion-help)
                            (let ((window (get-buffer-window "*Completions*")))
                              (with-current-buffer (window-buffer window)
                                (goto-char (point-min))
                                (let ((case-fold-search nil))
                                  (search-forward "Test [local/ID]")
                                  (set-window-point window (match-beginning 0))))))))
            (define-key minibuffer-local-must-match-map [f6]
                        (lambda ()
                          (interactive)
                          (delete-minibuffer-contents)
                          (insert "Test [local/id]")
                          (exit-minibuffer)))
            (should
             (equal "Test [local/id]"
                    (minibuffer-with-setup-hook
                        (lambda ()
                          (setq unread-command-events (append (kbd "<f5> C-c C-p <f6>") nil)))
                      (emacsvox-aural-ui--with-voice-audition
                       (lambda ()
                         (push (condition-case err
                                   (emacsvox-aural-ui--voice-at-completion choices)
                                 (user-error 'ambiguous)
                                 (error err))
                               heard))
                       (lambda () (emacsvox-aural-ui--read-choice "Voice? " choices))))))
            (should (equal heard
                           (list (pcase input
                                   ("Other" "Other voice")
                                   ("TEST [Local/Id]" 'ambiguous)
                                   (_ "Test [local/ID]")))))))))))

(provide 'emacsvox-aural-ui-tests)

;;; emacsvox-aural-ui-tests.el ends here

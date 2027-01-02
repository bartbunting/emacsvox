;;; emacsvox-wizards-tests.el --- Wizards advice tests -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'ert-x)
(defvar emacsvox-table-clipboard)
(require 'cperl-mode)
(load "emacsvox-wizards" nil nil)
(load "emacsvox-extras" nil nil)

(ert-deftest emacsvox-wizards-sorts-saved-options-before-opening-customize ()
  "The first Customize command can open an alphabetical list of saved options."
  (let (options)
    (cl-letf (((get 'fill-column 'saved-value) '(72))
              ((get 'case-fold-search 'saved-value) '(t))
              ((symbol-function 'emacsvox-icon) #'ignore)
              ((symbol-function 'emacsvox-speak-mode-line) #'ignore)
              ((symbol-function 'custom-buffer-create)
               (lambda (items &rest _) (setq options items))))
      (emacsvox-wizards-customize-saved "^\\(fill-column\\|case-fold-search\\)$"))
    (should (equal options '((case-fold-search custom-variable)
                             (fill-column custom-variable))))))

(ert-deftest emacsvox-wizards-color-at-point-without-color-names ()
  "Report Emacs's colours when the optional naming library is absent."
  (let ((features (remq 'name-this-color features))
        (ems--color-table (make-hash-table :test #'equal))
        (load-path nil))
    (cl-letf (((symbol-function 'foreground-color-at-point) (lambda () "red"))
              ((symbol-function 'background-color-at-point) (lambda () "blue")))
      (should (string-suffix-p "red on blue" (emacsvox-wizards-color-at-point))))))

(ert-deftest emacsvox-wizards-color-wheel-checks-before-prompting ()
  "Explain the missing package before asking for a starting colour."
  (let ((features (remq 'name-this-color features))
        (load-path nil))
    (cl-letf (((symbol-function 'read-color)
               (lambda (&rest _) (ert-fail "Unexpected colour prompt"))))
      (let ((err (should-error (call-interactively #'emacsvox-wizards-color-wheel)
                               :type 'user-error)))
        (should (string-match-p "name-this-color" (error-message-string err)))))))

(ert-deftest emacsvox-wizards-voice-sampler-follows-the-active-palette ()
  "Named samples retain their identity instead of freezing legacy presets."
  (let ((buffer (generate-new-buffer " *voice-sampler-test*"))
        (emacsvox-aural-voice-palette-registry
         (copy-hash-table emacsvox-aural-voice-palette-registry))
        (emacsvox-aural-voice-palette-override 'sampler-test))
    (unwind-protect
        (save-current-buffer
          (emacsvox-aural-register-voice-palette-data
           '(:schema-version 3 :id sampler-test :summary "Sampler test voices"
             :parent acss-default :routing owned
             :entries ((bolden :personality voice-animate :choices nil))))
          (cl-letf (((symbol-function 'voice-setup-defined-voices)
                     (lambda () '(voice-bolden)))
                    ((symbol-function 'get-buffer-create) (lambda (_) buffer))
                    ((symbol-function 'pop-to-buffer)
                     (lambda (target &rest _) (set-buffer target))))
            (emacsvox-wizards-show-voices))
          (with-current-buffer buffer
            (should (equal (buffer-string) "This is a sample of voice-bolden.\n"))
            (let* ((voice-lock-mode t)
                   (prepared (emacsvox-aural-prepare-text (buffer-string)))
                   (content (emacsvox-aural-concrete-plan-content
                             (emacsvox-aural-concrete-plan-at 0 prepared))))
              (should (eq (emacsvox-aural-concrete-content-voice-request content)
                          'bolden)))))
      (kill-buffer buffer))))

(defun emacsvox-test--remove-wizards-advice (target advice)
  "Remove ADVICE from TARGET and discard both test functions."
  (when (advice-member-p advice target)
    (advice-remove target advice))
  (fmakunbound target)
  (fmakunbound advice))

(ert-deftest emacsvox-wizards-detects-native-advice-by-function-name ()
  "Native Emacsvox advice is recognized from its function name."
  (let ((target 'emacsvox-test--wizards-target)
        (advice 'emacsvox--advice-wizards-test-after))
    (fset target (lambda () (interactive)))
    (fset advice (lambda (&rest _)))
    (unwind-protect
        (progn
          (should-not (emacsvox-wizards--advised-p target))
          (advice-add target :after advice)
          (should (emacsvox-wizards--advised-p target)))
      (emacsvox-test--remove-wizards-advice target advice))))

(ert-deftest emacsvox-wizards-detects-native-advice-by-property ()
  "Named Emacsvox advice is recognized even with a generic function name."
  (let ((target 'emacsvox-test--wizards-property-target)
        (advice 'emacsvox-test--generic-after))
    (fset target (lambda () (interactive)))
    (fset advice (lambda (&rest _)))
    (unwind-protect
        (progn
          (advice-add target :after advice '((name . emacsvox-wizards)))
          (should (emacsvox-wizards--advised-p target)))
      (emacsvox-test--remove-wizards-advice target advice))))

(ert-deftest emacsvox-wizards-display-pod-uses-current-cperl-program ()
  "POD rendering uses the current CPerl program variable."
  (let ((cperl-pod2man-program "current-pod2man")
        (buffer-name "Man /tmp/emacsvox-example.pod")
        process-arguments
        sentinel-arguments)
    (unwind-protect
        (cl-letf (((symbol-function 'cperl-pod2man-build-command)
                   (lambda () "render-pod %s"))
                  ((symbol-function 'start-process)
                   (lambda (&rest arguments)
                     (setq process-arguments arguments)
                     'pod-process))
                  ((symbol-function 'set-process-sentinel)
                   (lambda (&rest arguments)
                     (setq sentinel-arguments arguments))))
          (emacsvox-wizards-display-pod-as-manpage
           "/tmp/emacsvox-example.pod")
          (should
           (equal process-arguments
                  (list
                   "current-pod2man" (get-buffer buffer-name)
                   "sh" "-c"
                   "render-pod /tmp/emacsvox-example.pod | nroff -man ")))
          (should
           (equal sentinel-arguments
                  '(pod-process Man-bgproc-sentinel))))
      (let ((buffer (get-buffer buffer-name)))
        (when buffer (kill-buffer buffer))))))

(ert-deftest emacsvox-wizards-property-inspection-repeats-and-reports-refusal ()
  "Inspect the same tooltip twice, even with message speech disabled."
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "Fruit")
      (goto-char (point-min))
      (dolist (emacsvox-speak-messages '(nil t))
        (dolist (case '(absent plain marked stripped refused))
          (let* ((kill-ring (list "Earlier")) (kill-ring-yank-pointer kill-ring)
                 (interprogram-cut-function nil) (interprogram-paste-function nil)
                 (kill-transform-function
                  (pcase case
                    ('stripped #'substring-no-properties)
                    ('refused #'ignore)))
                 (emacsvox-last-message nil)
                 (value (concat "Red " (if (eq case 'plain) "Pear"
                                         (propertize "Pear" 'secret t)) " Jam")))
            (set-text-properties (point-min) (point-max)
                                 (unless (eq case 'absent) (list 'help-echo value)))
            (dotimes (_ 2)
              (let* ((out (emacsvox-test--command-output #'emacsvox-show-property-at-point))
                     (wire (car out)))
                (should (= 1 (length (cadr out))))
                (if (eq case 'absent)
                    (should (string-search "No property set at point" wire))
                  (should (string-search "Red Pear Jam" wire))
                  (unless (eq case 'plain)
                    (emacsvox-test--check-live-only out "Pear")
                    (should-not (string-search "Pear" emacsvox-last-message))))
                (if (eq case 'refused)
                    (should (string-search "Nothing copied" wire (string-search "Jam" wire)))
                  (should-not (string-search "Nothing copied" wire)))))
            (if (memq case '(absent refused))
                (should (equal kill-ring '("Earlier")))
              (should (equal value (car kill-ring)))
              (when (memq case '(marked stripped))
                (should (equal "Red hidden password Jam"
                               (emacsvox-aural--replay-copy (car kill-ring))))
                (save-window-excursion
                  (with-temp-buffer
                    (switch-to-buffer (current-buffer))
                    (let ((out (emacsvox-test--command-output #'yank)))
                      (should (equal "Red Pear Jam" (buffer-string)))
                      (emacsvox-test--check-live-only out "Pear"))))))))))))

(ert-deftest emacsvox-wizards-inspecting-fields-protects-values-and-last-kill ()
  "Inspect real password fields without copying or announcing their values."
  (require 'eww)
  (require 'wid-edit)
  (let* ((kill-ring (list "Previous")) (kill-ring-yank-pointer kill-ring)
         (interprogram-cut-function nil) (interprogram-paste-function nil)
         (message-log-max 1000) (inhibit-message nil)
         (emacsvox-speak-messages t) (emacsvox-use-icons nil)
         (tts-quiet nil) (tts-program "log-null")
         (tts-speaker-process (make-pipe-process :name "inspect" :noquery t))
         (tts-notify-process tts-speaker-process)
         (emacsvox-aural-presentation-history nil))
    (unwind-protect
        (save-window-excursion
          (dolist (property '(eww-form field secret detail nested face invisible))
            (with-temp-buffer
              (switch-to-buffer (current-buffer))
              (pcase property
                ((or 'eww-form 'field 'face)
                 (eww-form-text
                  '(input ((type . "password") (value . "Cardamom") (size . "8")))))
                ('secret (widget-create 'editable-field :secret ?* :value "Cardamom")
                         (widget-setup))
                ('invisible (insert (propertize "Fold" 'invisible 'outline)))
                (_ (let ((value (propertize "Cardamom" 'secret t)))
                     (insert (propertize "Description" property
                                         (if (eq property 'nested) (list value) value))))))
              (goto-char (point-min))
              (let ((completing-read-function (lambda (&rest _) (symbol-name property)))
                    (emacsvox-last-message nil)
                    (start (with-current-buffer "*Messages*" (point-max-marker)))
                    (expected (pcase property
                                ('face "eww-form-text")
                                ('invisible "outline")
                                ('detail "hidden password")
                                ('nested "hidden text")
                                (_ "Hidden password. Nothing copied"))))
                (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () "")))
                  (call-interactively #'emacsvox-show-property-at-point)
                  (emacsvox-aural-flush-pending-deliveries tts-notify-process))
                (cond
                 ((memq property '(face invisible)) (should (equal (car kill-ring) expected)))
                 ((memq property '(detail nested))
                  (should (string-search "Cardamom" (car kill-ring)))
                  (should (equal expected (emacsvox-aural--replay-copy (car kill-ring)))))
                 (t (should (equal kill-ring '("Previous")))))
                (when (display-graphic-p)
                  (should (equal emacsvox-last-message expected)))
                (with-current-buffer "*Messages*"
                  (let ((printed (buffer-substring start (point-max))))
                    (when (memq property '(detail nested))
                      (should (string-search "Cardamom" printed)))
                    (should-not (string-search "Cardamom" (emacsvox-aural--replay-copy printed)))))
                (when (eq property 'secret)
                  (should (= ?C (get-text-property (point) 'secret))))
                (when (eq property 'eww-form)
                  (should (equal "Cardamom" (plist-get (get-text-property 1 property)
                                                       :value))))))))
      (delete-process tts-speaker-process))))

(defvar tts-default-voice)
(defvar emacsvox-test--wizard-evaluations 0)

(ert-deftest emacsvox-wizards-review-printed-evaluation ()
  "Read printed results without retaining marked values in Recent Feedback."
  (require 'emacsvox-advice)
  (require 'emacsvox-aural-history)
  (let* ((secret (propertize "PrivateSample" 'secret ?*))
         (label (propertize "Title" 'help-echo secret))
         (tts-speaker-process (make-pipe-process :name "review" :noquery t))
         (tts-notify-process nil) (tts-default-voice 'neutral)
         (tts-quiet nil) (tts-program "log-null")
         (emacsvox-use-icons nil) (emacsvox-speak-messages nil)
         (emacsvox-aural-presentation-history-limit 12)
         (emacsvox-aural-presentation-history nil)
         (queue (symbol-function 'tts--protocol-queue-text)) packets)
    (unwind-protect
        (save-window-excursion
          (cl-letf (((symbol-function 'process-send-string) #'ignore)
                    ((symbol-function 'tts--protocol-queue-text)
                     (lambda (text) (push text packets) (funcall queue text))))
            (dolist (value (list secret (list 'item secret) label (vector label)
                                 '(ordinary "Visible")))
              (let ((emacsvox-test--wizard-evaluations 0))
                (funcall-interactively
                 #'emacsvox-wizards-show-eval-result
                 (list 'progn '(cl-incf emacsvox-test--wizard-evaluations)
                       (list 'quote value)))
                (should (= emacsvox-test--wizard-evaluations 1)))
              (should (equal (buffer-name) "*emacsvox:Eval*"))
              (should (eq major-mode 'emacs-lisp-mode))
              (setq packets nil)
              (call-interactively #'emacsvox-speak-buffer)
              (emacsvox-aural-flush-pending-deliveries tts-speaker-process)
              (let ((spoken (apply #'concat (nreverse packets))))
                (if (equal (car-safe value) 'ordinary)
                    (should (string-search "Visible" spoken))
                  (should (string-search "PrivateSample" (buffer-string)))
                  (should (string-search "PrivateSample" spoken)))
                (should-not (string-search "PrivateSample"
                                           (prin1-to-string emacsvox-aural-presentation-history)))))))
      (delete-process tts-speaker-process)
      (when-let* ((buffer (get-buffer "*emacsvox:Eval*"))) (kill-buffer buffer)))))

(ert-deftest emacsvox-wizards-graphical-open-eval-result ()
  "Interrupt old speech before the opening sound and the result buffer name."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-advice)
  (require 'emacsvox-keymap)
  (let* ((tts-speaker-process (make-pipe-process :name "result" :noquery t))
         (tts-notify-process nil) (tts-default-voice 'neutral)
         (tts-program "log-null") (tts-quiet nil)
         (emacsvox-play-program nil) (emacsvox-speak-messages nil)
         (emacs-lisp-mode-hook (list (lambda () (setq-local emacsvox-use-icons t))))
         events spoken)
    (unwind-protect
        (save-window-excursion
          (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                    ((symbol-function 'process-send-string)
                     (lambda (p text)
                       (when (eq p tts-speaker-process)
                         ;; A capital cue can separate the two parts of the name.
                         (dolist (line (split-string text "\n" t))
                           (cond
                            ((equal line "s") (push 'stop events))
                            ((string-search "open-object" line) (push 'open events))
                            ((string-match "^q {\\(.*\\) }$" line)
                             (unless spoken (push 'speech events))
                             (push (match-string 1 line) spoken))))))))
            (funcall-interactively (key-binding (kbd "ESC M-:")) '(list 4 5))
            (emacsvox-aural-flush-pending-deliveries tts-speaker-process)
            (should (string-search "(4 5)" (buffer-string)))
            (should (equal (nreverse events) '(stop open speech)))
            (should (string-search "*emacsvox:Eval*" (apply #'concat (nreverse spoken))))))
      (delete-process tts-speaker-process)
      (when-let* ((buffer (get-buffer "*emacsvox:Eval*"))) (kill-buffer buffer)))))

(ert-deftest emacsvox-wizards-tex-ties-stop-at-the-first-gap-without-words ()
  "Even a long prefix must leave punctuation and line breaks alone."
  (require 'emacsvox-test-speech)
  (pcase-dolist (`(,before ,prefix ,after)
                 '(("" (4) "") ("Apple" 4 "Apple") ("Apple, Pear" (4) "Apple, Pear")
                   ("Apple  , Pear" 2 "Apple  , Pear") ("One Two" 0 "One Two")
                   ("Apple  Pear Plum" nil "Apple~Pear Plum")
                   ("Apple\tPear\nPlum" (4) "Apple~Pear\nPlum")))
    (with-temp-buffer
      (insert before)
      (goto-char 1)
      (let ((out (emacsvox-test--command-output 'emacsvox-wizards-tex-tie-current-word prefix)))
        (should (equal (buffer-string) after))
        (if (equal before after)
            (should-not (nth 1 out))
          (should (string-search "/modified-object." (car out)))
          (should (string-search "Apple Pear" (car out)))
          (should-not (string-search "Plum" (car out))))))))

(ert-deftest emacsvox-wizards-end-of-word-honours-prefixes ()
  "Handle a universal prefix and a plain minus just like word movement."
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (insert "Pear Plum Blue Red Green")
    (goto-char 1)
    (let ((out (emacsvox-test--command-output 'emacsvox-wizards-end-of-word '(4))))
      (should (looking-at " Green"))
      (unless noninteractive (should (string-search "Green" (car out)))))
    (emacsvox-test--command-output 'emacsvox-wizards-end-of-word '-)
    (should (looking-at "Red"))
    (emacsvox-test--command-output 'emacsvox-wizards-end-of-word 0)
    (should (looking-at "Red"))))

(ert-deftest emacsvox-wizards-lacheck-uses-one-visited-file ()
  "Give the checker a complete filename and decline a buffer with no file."
  (with-temp-buffer
    (let ((file (expand-file-name "Fruit Catalogue.tex")) commands)
      (cl-letf (((symbol-function 'compile)
                 (lambda (command &rest _)
                   (push (split-string-shell-command command) commands))))
        (let ((buffer-file-name file))
          (call-interactively 'emacsvox-wizards-lacheck-buffer-file))
        (should-error (call-interactively 'emacsvox-wizards-lacheck-buffer-file)
                      :type 'user-error)
        (should (equal commands (list (list "lacheck" file))))))))

(ert-deftest emacsvox-wizards-clipfile-protects-unsaved-edits ()
  "Preserve an open draft, and keep the file open after a successful copy."
  (ert-with-temp-directory root
    (let* ((emacsvox-clipfile-file (expand-file-name "clipboard" root))
           (require-final-newline nil)
           (make-backup-files nil)
           (editor (progn (with-temp-file emacsvox-clipfile-file (insert "Saved"))
                          (find-file-noselect emacsvox-clipfile-file))))
      (unwind-protect
          (with-temp-buffer
            (insert "Fresh\ntext")
            (with-current-buffer editor (goto-char (point-max)) (insert " draft"))
            (should-error (emacsvox-clipfile-copy (point-min) (point-max))
                          :type 'user-error)
            (with-current-buffer editor
              (should (equal (buffer-string) "Saved draft"))
              (should (buffer-modified-p))
              (revert-buffer t t))
            (should (equal (with-current-buffer editor (buffer-string)) "Saved"))
            (with-temp-file emacsvox-clipfile-file (insert "Newer"))
            (let ((err (should-error (emacsvox-clipfile-copy (point-min) (point-max))
                                     :type 'user-error)))
              (should (string-search "changed on disk" (error-message-string err))))
            (with-current-buffer editor
              (should (equal (buffer-string) "Saved"))
              (revert-buffer t t)
              (should (equal (buffer-string) "Newer")))
            (should (string-prefix-p "Copied 2 lines"
                                     (emacsvox-clipfile-copy (point-min) (point-max))))
            (with-current-buffer editor
              (should (equal (buffer-string) "Fresh\ntext"))
              (should-not (buffer-modified-p)))
            (with-temp-buffer
              (insert-file-contents emacsvox-clipfile-file)
              (should (equal (buffer-string) "Fresh\ntext"))))
        (when (buffer-live-p editor)
          (with-current-buffer editor (set-buffer-modified-p nil) (kill-buffer)))))))

(ert-deftest emacsvox-wizards-clipfile-paste-uses-the-inserted-span ()
  "Paste once and count the inserted lines regardless of the old mark."
  (ert-with-temp-directory root
    (let ((emacsvox-clipfile-file (expand-file-name "clipboard" root)))
      (with-temp-file emacsvox-clipfile-file (insert "Café\nPears"))
      (dolist (old '(nil 1 12))
        (with-temp-buffer
          (insert "Before After")
          (goto-char 8)
          (when old (push-mark old t t))
          (should (string-prefix-p "Yanked 2 lines"
                                   (call-interactively #'emacsvox-clipfile-paste)))
          (should (equal (buffer-string) "Before Café\nPearsAfter"))
          (should (equal (buffer-substring (mark t) (point)) "Café\nPears"))
          (should (looking-at "After"))))
      (with-temp-file emacsvox-clipfile-file)
      (with-temp-buffer
        (insert "Before")
        (push-mark 1 t)
        (should-error (emacsvox-clipfile-paste) :type 'user-error)
        (should (equal (point) (point-max)))
        (should (equal (mark t) 1))))))

(ert-deftest emacsvox-wizards-clipfile-table-paste-checks-the-table ()
  "A prefix uses the table clipboard even when there is no file clipboard."
  (require 'emacsvox-table-ui)
  (with-temp-buffer
    (let ((emacsvox-table-clipboard nil)
          (current-prefix-arg '(4)))
      (should-error (call-interactively #'emacsvox-clipfile-paste) :type 'user-error)
      (should (= 0 (buffer-size)))
      (setq emacsvox-table-clipboard (emacsvox-table-make-table [["Pears" "Plums"]]))
      (call-interactively #'emacsvox-clipfile-paste)
      (should (string-match-p "Pears.*Plums" (buffer-string))))))

(provide 'emacsvox-wizards-tests)
;;; emacsvox-wizards-tests.el ends here

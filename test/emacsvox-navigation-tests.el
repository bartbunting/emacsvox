;;; emacsvox-navigation-tests.el --- Source navigation advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated source navigation advice.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'emacsvox-advice)
(require 'emacsvox-test-speech)
(require 'text-property-search)

(defconst emacsvox-test--navigation-direct-advice
  '((find-library :after emacsvox--advice-find-library-after)
    (find-function :after emacsvox--advice-find-function-after)
    (find-function-at-point :after
     emacsvox--advice-find-function-at-point-after)
    (find-variable :after emacsvox--advice-find-variable-after)
    (find-variable-at-point :after
     emacsvox--advice-find-variable-at-point-after)
    (find-function-on-key :after
     emacsvox--advice-find-function-on-key-after)
    (imenu :after emacsvox--advice-imenu-after)
    (text-property-search-backward :filter-return
     emacsvox--advice-text-property-search-backward-filter-return)
    (text-property-search-forward :filter-return
     emacsvox--advice-text-property-search-forward-filter-return)
    (help-goto-next-page :around emacsvox--help-page-move)
    (help-goto-previous-page :around emacsvox--help-page-move)
    (ielm :after emacsvox--advice-ielm-after)
    (where-is :around emacsvox--advice-where-is-around)
    (find-tag :after emacsvox--advice-find-tag-after)
    (pop-tag-mark :after emacsvox--advice-pop-tag-mark-after)
    (tags-loop-continue :after
     emacsvox--advice-tags-loop-continue-after))
  "Source navigation commands using individually named native advice.")

(ert-deftest emacsvox-navigation-advice-is-directly-registered ()
  "Migrated source navigation advice uses native advice directly."
  (dolist (entry emacsvox-test--navigation-direct-advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-line-report-keys-speak-every-request ()
  "Each position query speaks once, including repeats with message speech off."
  (with-temp-buffer
    (insert "First\nSecond\nThird\n")
    (goto-char (point-min))
    (forward-line 1)
    (let ((origin (point))
          (emacsvox-last-message nil)
          spoken notifications)
      (cl-letf (((symbol-function 'tts-speak)
                 (lambda (text) (push (substring-no-properties text) spoken)))
                ((symbol-function 'tts-notify)
                 (lambda (text &rest _) (push text notifications))))
        (dolist (echo '(t nil))
          (let ((emacsvox-speak-messages echo))
            (dolist (entry '(("C-x l" . "Page has 3 lines (1 + 2)")
                             ("C-e C-l" . "Line 2")))
              (let ((command (key-binding (kbd (car entry))))
                    (report (cdr entry)))
                (setq spoken nil)
                (dotimes (_ 2)
                  (should (equal (call-interactively command) report)))
                (should (equal spoken (list report report)))
                (should (equal emacsvox-last-message report))))))
        (should-not notifications)
        (should (= (point) origin))))))

(ert-deftest emacsvox-line-reports-preserve-lisp-calls-and-narrowing ()
  "Only the interactive query requests speech and it retains both line numbers."
  (with-temp-buffer
    (insert "First\nSecond\nThird\n")
    (goto-char (point-min))
    (forward-line 1)
    (narrow-to-region (point) (point-max))
    (forward-line 1)
    (let ((emacsvox-speak-messages nil)
          (emacsvox-last-message nil)
          (report "line 3 (narrowed line 2)")
          spoken)
      (cl-letf (((symbol-function 'tts-speak)
                 (lambda (text) (push (substring-no-properties text) spoken))))
        (should (equal (what-line) report))
        (should (stringp (count-lines-page)))
        (should-not spoken)
        (should (equal (call-interactively #'what-line) report))
        (should (equal spoken (list report)))
        (should (buffer-narrowed-p))))))

(ert-deftest emacsvox-find-library-feedback-is-target-aware ()
  "Only an interactive `find-library' invocation speaks the mode line."
  (let ((ems--interactive-fn-name 'find-library)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-speak-mode-line)
               (lambda () (push 'speak-mode-line events)))
              ((symbol-function 'emacsvox-speak-line)
               (lambda () (push 'speak-line events))))
      (emacsvox--advice-imenu-after)
      (emacsvox--advice-find-library-after))
    (should
     (equal
      (nreverse events)
      '((icon open-object) speak-mode-line)))))

(ert-deftest emacsvox-find-definition-feedback-is-target-aware ()
  "A matching find-definition command speaks its destination line."
  (let ((ems--interactive-fn-name 'find-variable-at-point)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-speak-line)
               (lambda () (push 'speak-line events))))
      (emacsvox--advice-find-function-after)
      (emacsvox--advice-find-variable-at-point-after))
    (should
     (equal
      (nreverse events)
      '((icon open-object) speak-line)))))

(ert-deftest emacsvox-imenu-feedback-is-target-aware ()
  "Only an interactive `imenu' invocation speaks its destination."
  (let ((ems--interactive-fn-name 'imenu)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-speak-line)
               (lambda () (push 'speak-line events))))
      (emacsvox--advice-find-function-on-key-after)
      (emacsvox--advice-imenu-after))
    (should
     (equal
      (nreverse events)
      '((icon large-movement) speak-line)))))

(ert-deftest emacsvox-property-search-speaks-matching-range ()
  "An interactive property-search hit is spoken and returned unchanged."
  (let ((ems--interactive-fn-name 'text-property-search-forward)
        (match (make-prop-match :beginning 3 :end 7 :value 'face))
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-speak-region)
               (lambda (start end)
                 (push (list 'speak-region start end) events))))
      (should
       (eq
        (emacsvox--advice-text-property-search-backward-filter-return
         match)
        match))
      (should
       (eq
        (emacsvox--advice-text-property-search-forward-filter-return
         match)
        match)))
    (should
     (equal
      (nreverse events)
      '((speak-region 3 7) (icon select-object))))))

(ert-deftest emacsvox-property-search-announces-a-miss ()
  "An interactive property-search miss warns, speaks, and returns nil."
  (let ((ems--interactive-fn-name 'text-property-search-backward)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-speak-line)
               (lambda () (push 'speak-line events))))
      (should-not
       (emacsvox--advice-text-property-search-backward-filter-return
        nil)))
    (should
     (equal
      (nreverse events)
      '((icon warn-user) speak-line)))))

(ert-deftest emacsvox-help-pages-report-moves-and-the-last-page ()
  "Scroll to the correct line once, keeping a boundary distinct from a page."
  (require 'emacsvox-test-speech)
  (require 'help-mode)
  (with-temp-buffer
    (insert "First page\nParagraph\n\f\nNext page\nLast paragraph\n")
    (help-mode)
    (goto-char (point-min))
    (let ((emacsvox-speak-messages nil))
      (dolist (step '((help-goto-next-page "Next page")
                      (help-goto-next-page "No next page" end)
                      (help-goto-next-page nil)
                      (help-goto-previous-page "Next page")
                      (help-goto-previous-page "First page")
                      (help-goto-previous-page nil)))
        (let* ((out (emacsvox-test--command-output (car step)))
               (wire (car out)) (stop (string-search "s\n" wire))
               (cue (string-search "/scroll." wire)))
          (if (cadr step)
              (progn
                (should (string-search (cadr step) wire))
                (if (nth 2 step) (should-not cue)
                  (should (and stop cue (< stop cue)))))
            (should-not (cadr out))))))))

(ert-deftest emacsvox-ielm-feedback-configures-and-speaks-header ()
  "Interactive IELM startup sets its header and speaks it in order."
  (let ((working-buffer
         (generate-new-buffer " *emacsvox-ielm-working*"))
        (ems--interactive-fn-name 'another-command)
        (header-line-format nil)
        events)
    (unwind-protect
        (let ((ielm-working-buffer working-buffer))
          (cl-letf (((symbol-function 'emacsvox-icon)
                     (lambda (icon)
                       (push (list 'icon icon) events)))
                    ((symbol-function 'emacsvox-speak-header-line)
                     (lambda () (push 'speak-header-line events))))
            (emacsvox--advice-ielm-after)
            (should-not header-line-format)
            (setq ems--interactive-fn-name 'ielm)
            (emacsvox--advice-ielm-after))
          (should header-line-format)
          (should
           (equal
            (nreverse events)
            '((icon open-object) speak-header-line))))
      (when (buffer-live-p working-buffer)
        (kill-buffer working-buffer)))))

(ert-deftest emacsvox-inserted-key-help-keeps-voices-and-recording-marks ()
  "Reading the inserted key name respects its own marks and voice."
  (cl-letf (((symbol-function 'orchard-test) (lambda () (interactive) t)))
    (dolist (command '(describe-key-briefly where-is))
      (dolist (kind '(all marked muted))
        (with-temp-buffer
          (use-local-map (make-sparse-keymap))
          (local-set-key (kbd "C-c ?") 'orchard-test)
          (setq-local voice-lock-mode t)
          (insert "Before. After.")
          (goto-char 9)
          (if (eq kind 'all)
              (overlay-put (make-overlay 2 12) 'secret t)
            (add-hook
             'after-change-functions
             (lambda (start end _old)
               (save-match-data
                 (save-excursion
                   (goto-char start)
                   (when (search-forward "?" end t)
                     (with-silent-modifications
                       (add-text-properties
                        (1- (point)) (point)
                        (if (eq kind 'muted) '(personality inaudible) '(secret t))))))))
             nil t))
          (let ((out (emacsvox-test--command-output
                      (lambda ()
                        (interactive)
                        (let ((this-command command))
                          (if (eq command 'where-is)
                              (funcall-interactively command 'orchard-test '(4))
                            (funcall-interactively command (kbd "C-c ?") '(4)
                                                   (current-buffer))))))))
            (should (string-search "C-c ?" (buffer-string)))
            (should (string-search "control c" (car out)))
            (if (eq kind 'muted)
                (should-not (string-search "question mark" (car out)))
              (emacsvox-test--check-live-only out "question mark"))
            (if (eq kind 'all)
                (emacsvox-test--check-live-only out "orchard-test")
              (should (string-search "orchard-test" (nth 2 out))))))))))

(ert-deftest emacsvox-key-names-keep-modifier-voices-local ()
  "A marked modifier and a voiced key can occur together."
  (dolist (prefix '("H-" "C-x @ h "))
    (let ((name (ems-canonicalize-key-description
                 (concat (propertize prefix 'secret t)
                         (propertize "?" 'personality 'animate)))))
      (should (equal name "hyper question mark"))
      (should-not (text-property-not-all 6 (length name) 'personality 'animate name))
      (should-not (get-text-property 0 'personality name))
      (let ((saved (emacsvox-aural--feedback-copy name)))
        (should (string-search "question mark" saved))
        (should-not (string-search "hyper" saved))))))

(ert-deftest emacsvox-where-is-speaks-each-named-key ()
  "Read each key in a list of bindings and preserve command names."
  (with-temp-buffer
    (use-local-map (make-sparse-keymap))
    (let ((this-command 'where-is) spoken)
      (cl-letf (((symbol-function 'test-M-RET) (lambda () (interactive) 5))
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest _) (push text spoken))))
        (local-set-key (kbd "H-s") 'test-M-RET)
        (local-set-key (kbd "C-S-<left>") 'test-M-RET)
        (dolist (insert '(nil (4)))
          (setq spoken nil)
          (let* ((stream (with-output-to-string
                           (funcall-interactively 'where-is 'test-M-RET insert)))
                 (answer (if insert (buffer-string) stream))
                 (template (if insert "test-M-RET (%s)" "test-M-RET is on %s"))
                 (hyper-first (string-search "H-s, " answer)))
            (should (equal answer (format template (if hyper-first "H-s, C-S-<left>"
                                                   "C-S-<left>, H-s"))))
            (let ((speech (car spoken)))
              (should-not (get-text-property 0 'face speech))
              (dolist (name '("hyper s" "control shift left"))
                (let ((start (string-search name speech)))
                  (should start)
                  (should-not (text-property-not-all
                               start (+ start (length name)) 'face 'help-key-binding speech)))))
            (should (equal spoken
                           (list (format template
                                         (if hyper-first
                                             "hyper s, control shift left"
                                           "control shift left, hyper s")))))))))))

(ert-deftest emacsvox-where-is-names-punctuation-keys ()
  "A comma can be a key as well as the separator between bindings."
  (with-temp-buffer
    (use-local-map (make-sparse-keymap))
    (let ((this-command 'where-is) (tts-punctuation-mode 'none) spoken)
      (cl-letf (((symbol-function 'test-punctuation) (lambda () (interactive) 7))
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest _) (push text spoken))))
        (local-set-key (kbd "C-c ,") 'test-punctuation)
        (local-set-key (kbd "C-c ;") 'test-punctuation)
        (funcall-interactively 'where-is 'test-punctuation '(4))
        (should (member (buffer-string)
                        '("test-punctuation (C-c ,, C-c ;)" "test-punctuation (C-c ;, C-c ,)")))
        (should (equal (length spoken) 1))
        (should (member (car spoken)
                        '("test-punctuation (control c comma, control c semicolon)"
                          "test-punctuation (control c semicolon, control c comma)")))))))

(ert-deftest emacsvox-where-is-follows-remapping-and-aliases ()
  "Speech and the printed answer agree, including with a prefix."
  (with-temp-buffer
    (use-local-map (make-sparse-keymap))
    (let ((this-command 'where-is) (emacsvox-speak-messages nil) spoken)
      (cl-letf (((symbol-function 'test-2C-command) (lambda () (interactive) 1))
                ((symbol-function 'test-replacement) (lambda () (interactive) 2))
                ((symbol-function 'test-original) (lambda () (interactive) 3))
                ((symbol-function 'test-alias) 'test-original)
                ((symbol-function 'emacsvox-aural-submit)
                 (lambda (text &rest args)
                   (should (eq 'core (plist-get args :module)))
                   (should (eq 'inspection (plist-get args :occasion)))
                   (should (eq 'key-binding (plist-get (plist-get args :facts) :field-kind)))
                   (push text spoken))))
        (local-set-key (kbd "C-c a") 'test-2C-command)
        (local-set-key (kbd "C-c b") 'test-alias)
        (local-set-key (kbd "C-c d") 'test-replacement)
        (local-set-key [remap test-2C-command] 'test-replacement)
        (cl-labels
            ((check (command insert printed announcement)
               (setq spoken nil)
               (erase-buffer)
               (insert "Before. ")
               (let ((stream (with-output-to-string
                               (should-not (funcall-interactively 'where-is command insert)))))
                 (should (equal stream (if insert "" printed)))
                 (should (equal (buffer-string) (concat "Before. " (and insert printed))))
                 (should (equal spoken (list announcement))))))
          (check 'test-2C-command nil
                 "test-2C-command is remapped to test-replacement, which is on C-c a"
                 "test-2C-command is remapped to test-replacement, which is on control c a")
          (check 'test-2C-command '(4)
                 "test-2C-command, remapped to test-replacement (C-c a)"
                 "test-2C-command, remapped to test-replacement (control c a)")
          (check 'test-original nil
                 "test-original is not on any key;\n its alias test-alias is on C-c b"
                 "test-original is not on any key;\n its alias test-alias is on control c b")
          (check 'test-original '(4)
                 "M-x test-original RET;\n its alias test-alias (C-c b)"
                 "meta x test-original return;\n its alias test-alias (control c b)"))
        (setq spoken nil)
        (should-error (funcall-interactively 'where-is nil))
        (should (string-match-p "alias test-alias"
                                (with-output-to-string (where-is 'test-original))))
        (should-not spoken)))))

(ert-deftest emacsvox-tag-navigation-feedback-is-target-aware ()
  "Only the matching tag command cues and speaks its destination."
  (let ((ems--interactive-fn-name 'tags-loop-continue)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-speak-line)
               (lambda () (push 'speak-line events))))
      (emacsvox--advice-find-tag-after "example")
      (emacsvox--advice-tags-loop-continue-after))
    (should
     (equal
      (nreverse events)
      '((icon open-object) speak-line)))))

(provide 'emacsvox-navigation-tests)
;;; emacsvox-navigation-tests.el ends here

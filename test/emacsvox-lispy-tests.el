;;; emacsvox-lispy-tests.el --- Lispy advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'package)
(package-initialize)
(require 'lispy)
(load (expand-file-name "../lisp/integrations/emacsvox-lispy.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-lispy-advice-is-current-and-direct ()
  "Current Lispy targets use native advice directly."
  (dolist (entry emacsvox-lispy--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-lispy-navigation-calls-original-once ()
  "Lispy navigation advice preserves the result and calls once."
  (with-temp-buffer
    (let ((ems--interactive-fn-name 'lispy-forward)
          (calls 0))
      (cl-letf (((symbol-function 'tts-notify) #'ignore)
                ((symbol-function 'emacsvox-icon) #'ignore))
        (should
         (eq 'moved
             (emacsvox--advice-lispy-forward-around
              (lambda ()
                (cl-incf calls)
                'moved))))
        (should (= calls 1))))))

(ert-deftest emacsvox-lispy-kills-read-only-their-own-edits ()
  "Compare the real kill commands with the buffer and queued speech."
  (require 'emacsvox-test-speech)
  (pcase-dolist
      (`(,key ,text ,pos ,count ,result ,spoken ,style)
       '(("C-k" "()" 2 nil "" "()" nil)
         ("C-k" "(Red)" 5 nil "(Red)" nil nil)
         ("C-k" "(Red Reed Blue)" 6 nil "(Red )" "Reed Blue" nil)
         ("C-k" "(Red Reed Blue)" 6 nil "(Red )" "Blue" protected)
         ("C-k" "(Red Reed Blue)" 6 nil "(Red )" "Blue" muted)
         ("M-k" "(Red Reed Blue)" 6 nil "(Red )" "Reed Blue" nil)
         ("M-d" "(Red Reed Blue)" 6 0 "(Red Reed Blue)" nil nil)
         ("M-d" "(Red Reed Blue)" 6 2 "(Red  )" "Reed Blue" nil)
         ("M-d" "(Red Reed Blue)" 6 nil "(Red  Blue)" "Reed" refused)
         ("M-DEL" "(Red Reed Blue)" 10 nil "(Red  Blue)" "Reed" joined)
         ("M-DEL" "(Red Reed Blue)" 10 2 "( Blue)" "Red +Reed" nil)))
    (ert-info ((format "%s %S %S" key count style))
      (with-temp-buffer
        (emacs-lisp-mode)
        (lispy-mode 1)
        (insert text)
        (goto-char pos)
        (pcase style
          ('protected (overlay-put (make-overlay 6 10) 'secret ?*))
          ('muted
           (setq-local voice-lock-mode t)
           (put-text-property 6 10 'personality 'inaudible)))
        (let* ((kill-ring (list "EarlierText")) (kill-ring-yank-pointer kill-ring)
               (interprogram-cut-function nil)
               (save-interprogram-paste-before-kill nil)
               (interprogram-paste-function (lambda () (ert-fail "Clipboard read")))
               (last-command (if (eq style 'joined) 'lispy-backward-kill-word 'ignore))
               (kill-transform-function (and (eq style 'refused) #'ignore))
               (command (key-binding (kbd key)))
               (out (emacsvox-test--command-output command count))
               (wire (car out)) (plans (cadr out)))
          (should (equal (buffer-string) result))
          (when (eq style 'muted) (should-not (string-search "Reed" wire)))
          (when (eq style 'joined) (should (equal (car kill-ring) "ReedEarlierText")))
          (when (eq style 'refused) (should (equal (car kill-ring) "EarlierText")))
          (dolist (copy (cons wire (cddr out)))
            (should-not (string-search "EarlierText" copy))
            (when (eq style 'protected) (should-not (string-search "Reed" copy))))
          (if (not spoken)
              (progn (should-not plans) (should-not (string-search "delete-object" wire)))
            (should (= 1 (length plans)))
            (let ((context (emacsvox-aural-concrete-plan-context (car plans)))
                  (facts (emacsvox-aural-concrete-plan-facts (car plans))))
              (should (eq 'lispy (plist-get context :module)))
              (should (eq 'edit (plist-get context :occasion)))
              (should (eq command (plist-get facts :code-edit-kind)))
              (should (memq 'object-changed (plist-get facts :events))))
            (should (string-match-p (concat "^q {.*" spoken) wire))
            (should (string-search "delete-object" wire))))))))

(ert-deftest emacsvox-lispy-yank-reviews-the-actual-insertion ()
  "Exercise C-y inside quotes with no mark and with an unrelated mark."
  (require 'emacsvox-test-speech)
  (dolist (case '(unmarked stale escaped protected selection))
    (ert-info ((symbol-name case))
      (with-temp-buffer
        (emacs-lisp-mode)
        (lispy-mode 1)
        (insert (if (eq case 'selection) "(Red Past Blue)" "(Red \"\" Blue)"))
        (goto-char (if (eq case 'selection) 6 7))
        (let* ((delete-selection-mode t) (transient-mark-mode t)
               (interprogram-paste-function nil) (interprogram-cut-function nil)
               (lispy-safe-paste nil) (lispy-safe-delete nil)
               (kill-ring (list (pcase case
                                  ('protected (propertize "PrivateValue" 'secret ?*))
                                  ('escaped "A\"B")
                                  (_ "Yard"))))
               (kill-ring-yank-pointer kill-ring)
               (command (key-binding (kbd "C-y"))))
          (pcase case
            ('selection (push-mark 10 t t))
            ('stale (push-mark 1 t)))
          (should (eq command 'lispy-yank))
          (let* ((out (emacsvox-test--command-output command))
                 (wire (car out)) (plans (cadr out)))
            (should (equal (buffer-string)
                           (pcase case
                             ('selection "(Red Yard Blue)")
                             ('protected "(Red \"PrivateValue\" Blue)")
                             ('escaped "(Red \"A\\\"B\" Blue)")
                             (_ "(Red \"Yard\" Blue)"))))
            (should (= 1 (length plans)))
            (should (eq 'lispy (plist-get (emacsvox-aural-concrete-plan-context
                                          (car plans)) :module)))
            (should (string-search "yank-object" wire))
            (should-not (string-match-p "Red\\|Blue\\|Past" wire))
            (pcase case
              ('protected
               (dolist (text (cons wire (cddr out)))
                 (should-not (string-search "PrivateValue" text))))
              ('escaped
               (should (string-search "A backslash" wire))
               (should (string-search "B " wire)))
              (_ (should (string-search "Yard" wire))))))))))

(ert-deftest emacsvox-lispy-delete-preserves-feedback-order ()
  "Interactive forward deletion presents feedback before calling once."
  (with-temp-buffer
    (insert "xy")
    (goto-char (point-min))
    (let ((ems--interactive-fn-name 'lispy-delete)
          (calls 0)
          events)
      (cl-letf
          (((symbol-function 'emacsvox-speak-edit-operation)
            (lambda (operation)
              (push (list 'edit operation) events)))
           ((symbol-function 'emacsvox-speak-char)
            (lambda (delete-p)
              (push (list 'character delete-p) events))))
        (should
         (eq
          (emacsvox--advice-lispy-delete-around
           (lambda (argument)
             (cl-incf calls)
             (push (list 'original argument) events)
             'deleted)
           2)
          'deleted)))
      (should (= calls 1))
      (should
       (equal
        (nreverse events)
        '((edit deletion) (character t) (original 2)))))))

(ert-deftest emacsvox-lispy-delete-is-quiet-programmatically ()
  "Programmatic forward deletion calls once without feedback."
  (let ((ems--interactive-fn-name nil)
        (calls 0)
        feedback)
    (cl-letf
        (((symbol-function 'emacsvox-speak-edit-operation)
          (lambda (&rest _) (setq feedback t)))
         ((symbol-function 'emacsvox-speak-char)
          (lambda (&rest _) (setq feedback t))))
      (should
       (eq
        (emacsvox--advice-lispy-delete-around
         (lambda (&rest _)
           (cl-incf calls)
           'programmatic-result)
         1)
        'programmatic-result)))
    (should (= calls 1))
    (should-not feedback)))

(ert-deftest emacsvox-lispy-show-uses-native-argument ()
  "Lispy display advice speaks its explicit string argument."
  (let (spoken)
    (cl-letf (((symbol-function 'emacsvox-icon) #'ignore)
              ((symbol-function 'tts-speak)
               (lambda (text) (setq spoken text))))
      (emacsvox--advice-lispy--show-before "details"))
    (should (equal spoken "details"))))

(provide 'emacsvox-lispy-tests)
;;; emacsvox-lispy-tests.el ends here

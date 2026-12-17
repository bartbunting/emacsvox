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

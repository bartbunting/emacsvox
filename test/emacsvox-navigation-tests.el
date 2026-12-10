;;; emacsvox-navigation-tests.el --- Source navigation advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated source navigation advice.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'emacsvox-advice)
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
    (help-goto-next-page :after
     emacsvox--advice-help-goto-next-page-after)
    (help-goto-previous-page :after
     emacsvox--advice-help-goto-previous-page-after)
    (ielm :after emacsvox--advice-ielm-after)
    (where-is :after emacsvox--advice-where-is-after)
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

(ert-deftest emacsvox-help-page-feedback-is-target-aware ()
  "Only the matching interactive Help page command speaks its destination."
  (let ((ems--interactive-fn-name 'help-goto-previous-page)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-speak-line)
               (lambda () (push 'speak-line events))))
      (emacsvox--advice-help-goto-next-page-after)
      (emacsvox--advice-help-goto-previous-page-after))
    (should
     (equal
      (nreverse events)
      '((icon scroll) speak-line)))))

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

(ert-deftest emacsvox-where-is-uses-explicit-definition ()
  "Interactive where-is feedback uses its native command definition."
  (let ((ems--interactive-fn-name 'where-is)
        events)
    (cl-letf (((symbol-function 'ems--get-where-is)
               (lambda (definition)
                 (push (list 'lookup definition) events)
                 "forward-char  control f"))
              ((symbol-function 'tts-speak)
               (lambda (text) (push (list 'speak text) events))))
      (emacsvox--advice-where-is-after 'forward-char))
    (should
     (equal
      (nreverse events)
      '((lookup forward-char)
        (speak "forward-char  control f"))))))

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

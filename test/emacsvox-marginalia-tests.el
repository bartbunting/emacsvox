;;; emacsvox-marginalia-tests.el --- Marginalia advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'cl-lib)
(require 'ert)
(require 'package)
(package-initialize)
(require 'marginalia)
(require 'emacsvox-test-speech)
(load (expand-file-name "../lisp/integrations/emacsvox-marginalia.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-marginalia-advice-is-current-and-direct ()
  "Current Marginalia targets use native advice directly."
  (dolist (entry emacsvox-marginalia--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(defun emacsvox-test--marginalia-plans (output)
  "Extract Marginalia transactions from OUTPUT."
  (cl-remove-if-not
   (lambda (plan)
     (eq 'marginalia (plist-get (emacsvox-aural-concrete-plan-context plan) :module)))
   (cadr output)))

(ert-deftest emacsvox-marginalia-mode-confirms-a-change-once ()
  "Use one sound and respect message speech, even when a hook runs."
  (let ((was-enabled marginalia-mode))
    (unwind-protect
        (progn
          (marginalia-mode -1)
          (dolist (messages '(t nil))
            (let ((emacsvox-speak-messages messages))
              (dolist (cue '(on off))
                (let* ((out (emacsvox-test--command-output 'marginalia-mode))
                       (plans (emacsvox-test--marginalia-plans out))
                       (wire (car out)))
                  (should (eq (eq cue 'on) (and marginalia-mode t)))
                  (should (= (length plans) 1))
                  (should (equal (list cue) (mapcar #'emacsvox-aural-concrete-action-cue
                                                     (emacsvox-aural-concrete-plan-before
                                                      (car plans)))))
                  (should (= (if messages 1 0)
                             (cl-count-if (lambda (chunk) (string-search "arginalia" chunk))
                                          (split-string wire "\n"))))))))
          (let ((out (emacsvox-test--command-output
                      (lambda () (interactive) (marginalia-mode 1)))))
            (should-not (emacsvox-test--marginalia-plans out))))
      (marginalia-mode (if was-enabled 1 -1)))))

(ert-deftest emacsvox-marginalia-graphical-cycle-reports-the-active-annotator ()
  "Ask twice for an annotator in a live variable prompt."
  (skip-unless (display-graphic-p))
  (let ((was-enabled marginalia-mode))
    (unwind-protect
        (progn
          (marginalia-mode 1)
          (dolist (messages '(t nil))
            (dolist (alternate '(t nil))
              (let* ((emacsvox-speak-messages messages)
                     (marginalia-annotators
                      (list (if alternate (list 'variable 'marginalia-annotate-variable 'none)
                              (list 'variable 'none))))
                     (unread-command-events '(f9 f9 13 7))
                     cues
                     (out
                      (cl-letf (((symbol-function 'emacsvox-queue-resource)
                                 (lambda (sound) (push (file-name-base sound) cues))))
                        (emacsvox-test--command-output
                         (lambda ()
                           (interactive)
                           (minibuffer-with-setup-hook
                               (lambda ()
                                 (setq-local emacsvox-use-icons t
                                             emacsvox-speak-messages messages)
                                 (insert "fill-column")
                                 (use-local-map (copy-keymap (current-local-map)))
                                 (local-set-key [f9] #'marginalia-cycle))
                             (read-variable "Variable: "))))))
                     (plans (emacsvox-test--marginalia-plans out))
                     (wire (car out)))
                (should (= (length plans) 2))
                (should (= 2 (1- (length (split-string wire "Use annotator")))))
                (should (string-search "none" wire))
                (should (eq alternate (and (string-search "marginalia-annotate-variable" wire) t)))
                (should-not (string-search "Cycled" wire))
                (should (= (if alternate 2 0) (cl-count "select-object" cues :test #'equal)))
                (dolist (plan plans)
                  (should (equal (and alternate '(state-changed))
                                 (plist-get (emacsvox-aural-concrete-plan-facts plan) :events))))))))
      (unless was-enabled (marginalia-mode -1)))))

(defvar emacsvox-google-kg-key)
(defvar emacsvox-test--marginalia-label nil "An ordinary variable.")

(defun emacsvox-test--marginalia-row (variable)
  "Review VARIABLE in a live completions window, then accept it."
  (let* ((was-enabled marginalia-mode)
         (name (symbol-name variable))
         (choices '("emacsvox-google-kg-key" "emacsvox-test--marginalia-label"))
         (completion-auto-select nil)
         (completion-show-help nil)
         (completions-format 'one-column)
         (minibuffer-completion-auto-choose nil)
         (unread-command-events '(?? f9 13 7))
         line output selected)
    (unwind-protect
        (save-window-excursion
          (unless was-enabled (marginalia-mode 1))
          (minibuffer-with-setup-hook
              (lambda ()
                (use-local-map (copy-keymap (current-local-map)))
                (local-set-key
                 [f9]
                 (lambda ()
                   (interactive)
                   (with-selected-window (get-buffer-window "*Completions*")
                     (goto-char (point-min))
                     (search-forward name)
                     (setq line (buffer-substring-no-properties (pos-bol) (pos-eol))
                           output (let ((voice-lock-mode t))
                                    (emacsvox-test--command-output 'emacsvox-speak-line))))
                   (delete-minibuffer-contents)
                   (insert name))))
            (setq selected
                  (completing-read
                   "Variable: "
                   (lambda (str pred action)
                     (if (eq action 'metadata) '(metadata (category . variable))
                       (complete-with-action action choices str pred)))
                   nil t))))
      (unless was-enabled (marginalia-mode -1)))
    (should (equal selected name))
    (cons line output)))

(ert-deftest emacsvox-marginalia-graphical-variable-rows-protect-explicit-secrets ()
  "Confirm the visible value, actual speech, history and diagnostics."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-google)
  (let ((emacsvox-google-kg-key "Oranges")
        (emacsvox-test--marginalia-label (concat "Red " (propertize "Oranges" 'secret t) " Pie")))
    (dolist (sym '(emacsvox-google-kg-key emacsvox-test--marginalia-label))
      (ert-info ((symbol-name sym))
        (pcase-let ((`(,line . ,out) (emacsvox-test--marginalia-row sym)))
          (should (string-search "Oranges" line))
          (should (string-search "Oranges" (car out)))
          (when (eq sym 'emacsvox-test--marginalia-label)
            (should (string-search "Red" (car out)))
            (should (string-search "Pie" (car out))))
          (dolist (part (cdr out))
            (should-not (string-search "Oranges" (format "%S" part)))))))
    (should (equal emacsvox-google-kg-key "Oranges"))))

(ert-deftest emacsvox-marginalia-graphical-visible-values-stay-readable ()
  "Ordinary folds in the source do not hide a word displayed in the list."
  (skip-unless (display-graphic-p))
  (let ((emacsvox-test--marginalia-label (concat "Red " (propertize "Pear" 'invisible t) " Pie")))
    (pcase-let ((`(,line ,wire . ,_) (emacsvox-test--marginalia-row
                                   'emacsvox-test--marginalia-label)))
      (should (string-search "Red Pear Pie" line))
      (should (string-search "Pear" wire)))))

(ert-deftest emacsvox-marginalia-graphical-quoted-strings-keep-voice-and-position ()
  "A quote changes offsets.  Two identical words can have different marks."
  (skip-unless (display-graphic-p))
  (let* ((emacsvox-test--marginalia-label
          (concat "A\" " (propertize "Pear" 'secret t) " Pear "
                  (propertize "Pip" 'secret t 'personality 'inaudible)))
         (out (emacsvox-test--marginalia-row 'emacsvox-test--marginalia-label))
         (wire (cadr out)))
    (should (string-search "Pear Pear Pip" (car out)))
    (should (= 3 (length (split-string wire "Pear"))))
    (should-not (string-search "Pip" wire))
    (let ((history (nth 3 out)))
      (should (string-search "hidden password" history))
      (should (string-search "Pear" history))
      (should-not (string-search "Pip" history)))))

(ert-deftest emacsvox-marginalia-respects-native-censoring-and-print-limits ()
  "Keep an existing mask and avoid hiding public words before a cutoff."
  (let* ((emacsvox-test--marginalia-label
          (concat "Red fruit" (propertize " Pie" 'secret t)))
         (marginalia-field-width 9)
         (sym 'emacsvox-test--marginalia-label)
         (label (marginalia--variable-value sym)))
    (should (equal (emacsvox-aural--feedback-copy label) "\"Red fruit\""))
    (let* ((marginalia-censor-variables (list sym))
           (label (marginalia--variable-value sym)))
      (should (equal label "*****"))
      (should (equal label (emacsvox-aural--feedback-copy label)))))
  (let* ((emacsvox-test--marginalia-label
          (concat "Red\u200e " (propertize "Pear" 'personality 'inaudible)
                  " " (propertize "Jam" 'secret t)))
         (label (marginalia--variable-value 'emacsvox-test--marginalia-label)))
    (should (eq 'inaudible (get-text-property (string-search "Pear" label) 'personality label)))
    (should (string-suffix-p "Pear hidden password\"" (emacsvox-aural--feedback-copy label)))))

(ert-deftest emacsvox-marginalia-graphical-variable-rows-protect-nested-values ()
  "Review lists and vectors that print the string before its text properties."
  (skip-unless (display-graphic-p))
  (let ((item (concat "Red " (propertize "Oranges" 'secret t))))
    (dolist (value (list (list item) (vector item) (list (cons 'a item))))
      (let* ((emacsvox-test--marginalia-label value)
             (out (emacsvox-test--marginalia-row 'emacsvox-test--marginalia-label)))
        ;; A narrow window can clip the last letters on the dotted pair.
        (should (string-search "Orang" (car out)))
        (should (string-search "Red" (cadr out)))
        (should (string-search "Orang" (cadr out)))
        (dolist (part (cddr out))
          (should-not (string-search "Orang" (format "%S" part))))))))

(ert-deftest emacsvox-marginalia-printed-values-follow-order-and-cutoffs ()
  "Only mask the protected occurrence, including with repeated strings."
  (let* ((visible (propertize "Pear" 'invisible t))
         (private (propertize "Pear" 'secret t))
         (emacsvox-test--marginalia-label (list visible private visible))
         (sym 'emacsvox-test--marginalia-label)
         (text (emacsvox-aural--feedback-copy (marginalia--variable-value sym))))
    (should (= 3 (length (split-string text "Pear"))))
    (should (string-search "hidden password" text (string-search "Pear" text)))
    (should (string-search "Pear" text (string-search "hidden password" text)))
    (let* ((marginalia-field-width 1)
           (short (emacsvox-aural--feedback-copy (marginalia--variable-value sym))))
      (should (string-search "Pear" short))
      (should-not (string-search "hidden" short)))))

(provide 'emacsvox-marginalia-tests)
;;; emacsvox-marginalia-tests.el ends here

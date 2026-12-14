;;; emacsvox-ivy-tests.el --- Ivy advice tests -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'package)
(package-initialize)
(require 'ivy)
(require 'emacsvox-advice)

(load
 (expand-file-name
  "../lisp/integrations/emacsvox-ivy.el"
  (file-name-directory (or load-file-name buffer-file-name)))
 nil nil)

(ert-deftest emacsvox-ivy-current-targets-exist ()
  "Every advised Ivy target exists in the installed package."
  (dolist (entry emacsvox-ivy--advice)
    (should (fboundp (car entry)))))

(ert-deftest emacsvox-ivy-advice-is-directly-registered ()
  "Ivy advice uses native advice directly."
  (dolist (entry emacsvox-ivy--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-ivy-read-uses-explicit-prompt ()
  "Ivy prompt advice uses its native PROMPT argument."
  (let (events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push icon events)))
              ((symbol-function 'tts-speak)
               (lambda (text) (push text events))))
      (emacsvox--advice-ivy-read-before "Choose: " '(a b)))
    (should (equal (nreverse events) '(open-object "Choose: ")))))

(ert-deftest emacsvox-ivy-navigation-is-target-aware ()
  "Only matching interactive candidate navigation speaks."
  (let ((ems--interactive-fn-name 'ivy-next-line)
        events)
    (cl-letf (((symbol-function 'emacsvox-ivy-speak-selection)
               (lambda () (push 'selection events)))
              ((symbol-function 'emacsvox-icon)
               (lambda (icon) (push icon events))))
      (emacsvox--advice-ivy-previous-line-after)
      (emacsvox--advice-ivy-next-line-after))
    (should (equal (nreverse events) '(selection select-object)))))

(defun emacsvox-ivy-test--read (keys &optional allow-input)
  "Run a real Ivy session with KEYS and return its answer, speech and cues."
  (let ((global-map (copy-keymap global-map))
        (ivy-use-selectable-prompt allow-input)
        (ivy-auto-select-single-candidate nil)
        (ivy-history nil)
        (ivy-last (make-ivy-state))
        (minibuffer-setup-hook '(emacsvox-minibuffer-setup-hook))
        (minibuffer-exit-hook '(emacsvox-minibuffer-exit-hook))
        (pre-command-hook nil)
        (post-command-hook nil)
        (emacsvox-minibuffer-dictionary (make-hash-table :test #'equal))
        answer speech cues)
    (cl-letf (((symbol-function 'tts-tracked-playback-completion-p)
               (lambda (&optional _) nil))
              ((symbol-function 'tts-stop) #'ignore)
              ((symbol-function 'tts-speak) (lambda (text) (push text speech)))
              ((symbol-function 'emacsvox-icon) (lambda (cue) (push cue cues)))
              ((symbol-function 'emacsvox-ivy-test--command)
               (lambda ()
                 (interactive)
                 (setq answer
                       (ivy-read "Pick: " '("red" "blue" "green")
                                 :require-match (not allow-input))))))
      (define-key global-map (kbd "C-c i") #'emacsvox-ivy-test--command)
      (save-window-excursion
        (execute-kbd-macro (vconcat (kbd "C-c i") (kbd keys)))))
    (list answer (nreverse speech) (nreverse cues))))

(ert-deftest emacsvox-ivy-accepts-the-announced-choice-without-tracking ()
  "An untracked server must not disrupt Ivy's post-command refresh."
  (pcase-let ((`(,answer ,speech ,_) (emacsvox-ivy-test--read "C-n RET")))
    (should (seq-some (lambda (text) (string-match-p "blue" text)) speech))
    (should (equal answer "blue"))))

(provide 'emacsvox-ivy-tests)
;;; emacsvox-ivy-tests.el ends here

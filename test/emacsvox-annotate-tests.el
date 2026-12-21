;;; emacsvox-annotate-tests.el --- Annotate advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'package)
(package-initialize)
(require 'annotate)
(require 'emacsvox-test-speech)
(load (expand-file-name "../lisp/integrations/emacsvox-annotate.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-annotate-advice-is-current-and-direct ()
  "Every Annotate target exists and uses native advice directly."
  (dolist (target emacsvox-annotate--advice-targets)
    (let ((function (intern (format "emacsvox--advice-%s-around" target))))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-annotate-add-feedback-is-target-aware ()
  "Only a new annotation gets the addition confirmation."
  (with-temp-buffer
    (text-mode)
    (insert "Red apples\n")
    (let ((annotate-autosave nil) (transient-mark-mode t)
          (emacsvox-speak-messages nil) (answer "Orchard"))
      (cl-labels ((edit ()
                    (car (emacsvox-test--command-output 'annotate-annotate))))
        (cl-letf (((symbol-function 'read-from-minibuffer)
                   (lambda (&rest _) answer))
                  ((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
          (should-not (string-search "Added annotation" (edit)))
          (goto-char 5)
          (push-mark 11 t t)
          (should (string-search "Added annotation" (edit)))
          (deactivate-mark)
          (should (annotate-annotation-at))
          (setq answer "Garden")
          (should-not (string-search "Added annotation" (edit)))
          (should (equal "Garden"
                         (annotate-annotation-get-annotation-text
                          (annotate-annotation-at))))
          (should-not (string-search "Added annotation" (edit)))
          (setq answer "")
          (should-not (string-search "Added annotation" (edit)))
          (should-not (annotate-annotation-at)))))))

(ert-deftest emacsvox-annotate-follows-the-reached-note ()
  "Read a note once with the line through other overlays and in either direction."
  (with-temp-buffer
    (text-mode)
    (insert "Title\nRed apples\nGreen pears\nYellow fruit\n")
    (let ((emacsvox-speak-messages nil) (voice-lock-mode t)
          (annotate-autosave nil))
      (goto-char 1)
      (cl-labels ((step (direction)
                    (emacsvox-test--command-output
                     (if (eq direction 'next) 'annotate-goto-next-annotation
                       'annotate-goto-previous-annotation)))
                  (check (out line)
                    (let ((wire (car out)))
                      (should (< (string-search "/large-movement." wire)
                                 (string-search line wire)
                                 (string-search "Sweet" wire)))
                      (should (= 1 (cl-count "d" (split-string wire "\n")
                                             :test #'equal)))
                      (should-not (string-search "Garden" wire))
                      (emacsvox-test--check-live-only out "Berries"))))
        (should (equal "" (car (step 'next))))
        (annotate-create-annotation
         11 23 (concat "Sweet " (propertize "Berries" 'secret t) " "
                       (propertize "Garden" 'personality 'inaudible)) nil)
        (annotate-create-annotation 37 42 "Summer" nil)
        (let ((emphasis (make-overlay 11 17)))
          (overlay-put emphasis 'priority 80)
          (overlay-put emphasis 'face 'italic))
        (goto-char 1)
        (check (step 'next) "Red")
        (should (string-search "Summer" (car (step 'next))))
        (should (equal "" (car (step 'next))))
        (check (step 'previous) "Green")
        (should (equal "" (car (step 'previous))))
        (annotate-toggle-annotation-text)
        (goto-char 1)
        (let ((out (step 'next)))
          (should (string-search "Red" (car out)))
          (should-not (string-search "Sweet" (prin1-to-string out))))))))

(ert-deftest emacsvox-annotate-note-on-a-blank-line ()
  "Keep a visible annotation with the line tone on a blank destination."
  (with-temp-buffer
    (text-mode)
    (insert "Heading\n   \nNext\n")
    (let ((emacsvox-speak-messages nil) (annotate-autosave nil))
      (annotate-create-annotation 9 12 "Orchard" nil)
      (goto-char (point-min))
      (let* ((out (emacsvox-test--command-output
                   'annotate-goto-next-annotation))
             (wire (car out)))
        (should (= (point) 9))
        (should (= 1 (length (cadr out))))
        (should (< (string-search "/large-movement." wire)
                   (string-match "^t [0-9]" wire)
                   (string-search "Orchard" wire)))
        (should-not (string-search "Next" wire))))))

(ert-deftest emacsvox-annotate-navigation-past-an-unrelated-overlay ()
  "A destination without an Annotate chain still has a readable line."
  (with-temp-buffer
    (insert "Heading\nRed apples\n")
    (let ((emacsvox-speak-messages nil))
      (overlay-put (make-overlay 9 12) 'annotation "Unrelated")
      (goto-char (point-min))
      (let ((wire (car (emacsvox-test--command-output
                        'annotate-goto-next-annotation))))
        (should (= (point) 9))
        (should (string-search "Red apples" wire))
        (should-not (string-search "Unrelated" wire))))))

(provide 'emacsvox-annotate-tests)
;;; emacsvox-annotate-tests.el ends here

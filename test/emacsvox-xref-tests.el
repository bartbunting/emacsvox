;;; emacsvox-xref-tests.el --- Xref advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated Xref advice.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'emacsvox-advice)
(require 'emacsvox-test-speech)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-xref.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(defconst emacsvox-test--xref-after-advice
  '((xref-find-definitions emacsvox--advice-xref-find-definitions-after)
    (xref-pop-marker-stack emacsvox--advice-xref-pop-marker-stack-after)
    (pop-tag-mark emacsvox--advice-pop-tag-mark-after)
    (xref-next-line emacsvox--advice-xref-next-line-after)
    (xref-prev-line emacsvox--advice-xref-prev-line-after)
    (xref-go-back emacsvox--advice-xref-go-back-after)
    (xref-find-apropos emacsvox--advice-xref-find-apropos-after)
    (xref-goto-xref emacsvox--advice-xref-goto-xref-after)
    (xref-find-definitions-other-frame
     emacsvox--advice-xref-find-definitions-other-frame-after)
    (xref-find-definitions-other-window
     emacsvox--advice-xref-find-definitions-other-window-after)
    (xref-show-location-at-point
     emacsvox--advice-xref-show-location-at-point-after)
    (xref-find-references emacsvox--advice-xref-find-references-after))
  "Native after-advice registrations in the Xref integration.")

(ert-deftest emacsvox-xref-advice-is-directly-registered ()
  "Xref advice uses current targets and uses native advice directly."
  (dolist (entry emacsvox-test--xref-after-advice)
    (pcase-let ((`(,target ,function) entry))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-xref-movement-feedback-is-target-aware ()
  "Only the matching Xref movement speaks and cues in upstream order."
  (let ((ems--interactive-fn-name 'xref-prev-line)
        events)
    (cl-letf (((symbol-function 'emacsvox-speak-line)
               (lambda () (push 'speak-line events)))
              ((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events))))
      (emacsvox--advice-xref-next-line-after)
      (emacsvox--advice-xref-prev-line-after))
    (should
     (equal
      (nreverse events)
      '(speak-line (icon large-movement))))))

(ert-deftest emacsvox-xref-alias-feedback-is-not-duplicated ()
  "Only the invoked Xref alias consumes its interactive target."
  (let ((ems--interactive-fn-name 'pop-tag-mark)
        events)
    (cl-letf (((symbol-function 'emacsvox-speak-line)
               (lambda () (push 'speak-line events)))
              ((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events))))
      (emacsvox--advice-xref-go-back-after)
      (emacsvox--advice-pop-tag-mark-after))
    (should
     (equal
      (nreverse events)
      '(speak-line (icon large-movement))))))

(ert-deftest emacsvox-xref-display-feedback-preserves-order ()
  "Displaying an Xref announces the result before its selection cue."
  (let ((ems--interactive-fn-name 'xref-show-location-at-point)
        events)
    (cl-letf (((symbol-function 'message)
               (lambda (&rest _) (push 'message events)))
              ((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events))))
      (emacsvox--advice-xref-show-location-at-point-after))
    (should
     (equal
      (nreverse events)
      '(message (icon select-object))))))

(ert-deftest emacsvox-xref-file-results-keep-verified-marks ()
  "Protect both parts of a result line in a modified, narrowed source."
  (with-temp-buffer
    (let* ((file (expand-file-name (generate-new-buffer-name "xref-sample") temporary-file-directory))
           (first (xref-make "A Pears and " (xref-make-file-location file 2 2)))
           (second (xref-make "Apples tree." (xref-make-file-location file 2 12)))
           (different (xref-make "Public fruit." (xref-make-file-location file 3 0))))
      (insert "Start\nA Pears and Apples tree.\n" (propertize "Changed text." 'secret t) "\n")
      (goto-char (point-min))
      (search-forward "Pears")
      (let ((ov (make-overlay (- (point) 5) (point))))
        (overlay-put ov 'secret t)
        (overlay-put ov 'invisible t))
      (search-forward "Apples")
      (put-text-property (- (point) 6) (point) 'personality 'voice-animate)
      (search-forward "tree")
      (put-text-property (- (point) 4) (point) 'personality 'inaudible)
      (narrow-to-region 1 6)
      (goto-char 3)
      (let ((buffer-file-name file))
        (with-temp-buffer
          (xref--xref-buffer-mode)
          (setq-local voice-lock-mode t)
          (let ((inhibit-read-only t))
            (xref--insert-xrefs (list (list "Sample" first second different))))
          (goto-char (point-min))
          (forward-line 1)
          (let ((out (emacsvox-test--command-output #'emacsvox-speak-line)))
            (emacsvox-test--check-live-only out "Pears")
            (should (string-search "Apples" (car out)))
            (should-not (string-search "tree" (car out))))
          (search-forward "Apples")
          (should (eq 'voice-animate (get-text-property (1- (point)) 'personality)))
          (forward-line 1)
          (let ((out (emacsvox-test--command-output #'emacsvox-speak-line)))
            (should (string-search "Public fruit" (car out)))
            (should (string-search "Public fruit" (nth 2 out))))))
      (should (= (point-max) 6))
      (should (= (point) 3))
      (should (buffer-modified-p)))))

(ert-deftest emacsvox-xref-buffer-results-keep-marked-words-out-of-records ()
  "Recover marks for a plain summary when its buffer location still agrees."
  (with-temp-buffer
    (insert "A " (propertize "Pear" 'secret t) " "
            (propertize "tree" 'personality 'voice-animate) ".")
    (let ((item (xref-make (concat "A Pear " (propertize "tree" 'personality 'inaudible) ".")
                           (xref-make-buffer-location (current-buffer) 3))))
      (with-temp-buffer
        (xref--xref-buffer-mode)
        (let ((inhibit-read-only t))
          (xref--insert-xrefs (list (list "Fruit" item))))
        (goto-char (point-min))
        (forward-line 1)
        (setq-local voice-lock-mode t)
        (let ((out (emacsvox-test--command-output #'emacsvox-speak-line)))
          (emacsvox-test--check-live-only out "Pear")
          (should-not (string-search "tree" (car out))))))))

(provide 'emacsvox-xref-tests)
;;; emacsvox-xref-tests.el ends here

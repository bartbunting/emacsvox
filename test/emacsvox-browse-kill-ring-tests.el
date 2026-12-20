;;; emacsvox-browse-kill-ring-tests.el --- Browse Kill Ring advice tests -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'emacsvox-test-speech)
(require 'package)
(package-initialize)
(require 'browse-kill-ring)

(load
 (expand-file-name
  "../lisp/integrations/emacsvox-browse-kill-ring.el"
  (file-name-directory (or load-file-name buffer-file-name)))
 nil nil)

(ert-deftest emacsvox-browse-kill-ring-current-targets-exist ()
  "Every advised target exists in the installed package."
  (dolist (entry emacsvox-browse-kill-ring--advice)
    (should (fboundp (car entry)))))

(ert-deftest emacsvox-browse-kill-ring-advice-is-directly-registered ()
  "Browse Kill Ring advice uses native advice directly."
  (dolist (entry emacsvox-browse-kill-ring--advice)
    (pcase-let ((`(,target ,function . ,_) entry))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-browse-kill-ring-feedback-is-target-aware ()
  "Only the matching interactive command produces feedback."
  (let ((ems--interactive-fn-name 'browse-kill-ring-forward)
        events)
    (cl-letf (((symbol-function 'emacsvox-speak-line)
               (lambda () (push 'line events)))
              ((symbol-function 'emacsvox-icon)
               (lambda (icon) (push icon events))))
      (emacsvox--advice-browse-kill-ring-previous-after)
      (emacsvox--advice-browse-kill-ring-forward-after))
    (should (equal (nreverse events) '(line select-object)))))

(defmacro emacsvox-test--with-kill-ring-browser (items &rest body)
  "Display ITEMS in a temporary kill ring browser and run BODY."
  (declare (indent 1))
  `(progn
     (skip-unless (not (get-buffer "*Kill Ring*")))
     (save-window-excursion
       (with-temp-buffer
         (switch-to-buffer (current-buffer))
         (let* ((kill-ring ,items) (kill-ring-yank-pointer kill-ring)
                (select-active-regions nil) (interprogram-cut-function nil)
                (interprogram-paste-function nil) (last-command nil)
                (browse-kill-ring-highlight-inserted-item nil)
                (browse-kill-ring-show-preview t)
                (browse-kill-ring-display-duplicates t)
                (emacsvox-speak-messages nil))
           (unwind-protect (progn ,@body)
             (when (get-buffer "*Kill Ring*") (kill-buffer "*Kill Ring*"))))))))

(ert-deftest emacsvox-browse-kill-ring-plain-text-keeps-only-the-marked-word-private ()
  "Check both duplicate entries, browser review, insertion and review of the draft."
  (dolist (style '(separated one-line))
    (let* ((browse-kill-ring-depropertize t)
           (browse-kill-ring-display-style style)
           (text (concat (propertize "Blue " 'face 'bold 'invisible t)
                         (propertize "Pear" 'emacsvox-aural--password-source t)
                         " Jam")))
      (emacsvox-test--with-kill-ring-browser
          (list (substring-no-properties text) text)
        (let ((destination (current-buffer)))
          (browse-kill-ring)
          (should (string-search "Pear" (car (emacsvox-test--command-output
                                              'emacsvox-speak-line))))
          (dolist (command (list (key-binding "n") 'emacsvox-speak-line
                                 (key-binding (kbd "RET")) 'emacsvox-speak-line))
            (ert-info ((format "%s %s" style command))
              (pcase-let ((`(,wire ,_ ,history ,diagnostics)
                           (emacsvox-test--command-output command)))
                (should (string-search "Blue" wire))
                (should (string-search "hidden password" wire))
                (should (string-search "Jam" wire))
                (dolist (result (list wire history diagnostics))
                  (should-not (string-search "Pear" result))))))
          (should (eq (current-buffer) destination))
          (should (equal text (buffer-string)))
          (should-not (get-text-property 1 'face))
          (should-not (get-text-property 1 'invisible))
          (should (eq (nth 1 kill-ring) text))
          (should (get-text-property 0 'invisible text)))))))

(ert-deftest emacsvox-browse-kill-ring-return-reads-only-the-paste ()
  "A paste can span lines and finish with point outside the insertion."
  (dolist (action '(save-and-restore bury-buffer kill-and-delete-window))
    (dolist (limit '(9 10))
      (ert-info ((format "%s %d" action limit))
        (emacsvox-test--with-kill-ring-browser (list "Blue\nPear")
          (let ((browse-kill-ring-quit-action action)
                (ems--large-text-size limit)
                (destination (current-buffer))
                (yank-transform-functions (list #'upcase)))
            (insert "WestEast")
            (goto-char 5)
            (set-marker (mark-marker) 2)
            (browse-kill-ring)
            (pcase-let* ((`(,wire ,plans ,history ,diagnostics)
                          (emacsvox-test--command-output (key-binding (kbd "RET"))))
                         (paste (cl-find-if
                                 (lambda (plan)
                                   (memq 'object-changed
                                         (plist-get (emacsvox-aural-concrete-plan-facts plan)
                                                    :events)))
                                 plans)))
              (with-current-buffer destination
                (should (equal (buffer-string) "WestBLUE\nPEAREast"))
                (should (= 2 (mark t))))
              (should (string-search "/yank-object." wire))
              (should (string-search "/close-object." wire))
              (dolist (result (list wire history diagnostics))
                (should-not (string-match-p "West\\|East" result)))
              (if (= limit 9)
                  (should (string-search "Pasted 9 characters" wire))
                (should (string-search "BLUE" wire))
                (should (string-search "PEAR" wire)))
              (should paste)
              (should (eq 'browse-kill-ring
                          (plist-get (emacsvox-aural-concrete-plan-context paste) :module))))))))))

(provide 'emacsvox-browse-kill-ring-tests)
;;; emacsvox-browse-kill-ring-tests.el ends here

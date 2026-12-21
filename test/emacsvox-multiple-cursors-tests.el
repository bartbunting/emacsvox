;;; emacsvox-multiple-cursors-tests.el --- multiple-cursors tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'package)
(package-initialize)
(require 'multiple-cursors)
(load (expand-file-name "../lisp/integrations/emacsvox-multiple-cursors.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-multiple-cursors-advice-is-current-and-direct ()
  "Current multiple-cursors targets use native advice directly."
  (dolist (entry emacsvox-multiple-cursors--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(require 'emacsvox-test-speech)

(defun emacsvox-mc-test--select (text start end)
  "Prepare a selection from START to END in TEXT."
  (insert text)
  (goto-char start)
  (push-mark start t t)
  (goto-char end)
  (setq mark-active t deactivate-mark nil))

(defun emacsvox-mc-test--check (command count cue &optional prefix)
  "Check the real cursor COUNT, speech and CUE after COMMAND with PREFIX."
  (let* ((out (emacsvox-test--command-output command prefix))
         (wire (car out))
         (plans (cl-remove-if-not
                 (lambda (plan)
                   (eq (plist-get (emacsvox-aural-concrete-plan-context plan) :module)
                       'multiple-cursors))
                 (nth 1 out)))
         (sounds (cl-loop for name in '("mark-object" "deselect-object" "select-object")
                          when (string-search (concat "/" name ".") wire)
                          collect name)))
    (should (= count (mc/num-cursors)))
    (should (string-search (if (= count 1) "1 cursor " (format "%d cursors " count)) wire))
    (should (equal sounds (and cue (list cue))))
    (should (= 1 (length plans)))
    (when cue
      (should (equal '(operation-completed)
                     (plist-get (emacsvox-aural-concrete-plan-facts (car plans)) :events))))))

(ert-deftest emacsvox-multiple-cursors-count-in-both-directions ()
  "Each interactive command reports the cursor count after the change."
  (let ((transient-mark-mode t))
    (dolist (backward '(nil t))
      (with-temp-buffer
        (emacsvox-mc-test--select "red red red" (if backward 9 1) (if backward 12 4))
        (let ((add (if backward 'mc/mark-previous-like-this 'mc/mark-next-like-this))
              (skip (if backward 'mc/skip-to-previous-like-this 'mc/skip-to-next-like-this))
              (drop (if backward 'mc/unmark-previous-like-this 'mc/unmark-next-like-this)))
          (emacsvox-mc-test--check add 2 "mark-object")
          (emacsvox-mc-test--check skip 2 "select-object")
          (emacsvox-mc-test--check drop 1 "deselect-object")
          (emacsvox-mc-test--check add 2 "mark-object")
          (emacsvox-mc-test--check add 2 "select-object" 0)
          (emacsvox-mc-test--check add 1 "deselect-object" -1)
          (should-not multiple-cursors-mode))))))

(ert-deftest emacsvox-multiple-cursors-count-for-whole-selections ()
  "Check selection of lines and matches, including a single occurrence."
  (let ((transient-mark-mode t))
    (with-temp-buffer
      (emacsvox-mc-test--select "red" 1 4)
      (emacsvox-mc-test--check 'mc/mark-all-like-this 1 nil))
    (with-temp-buffer
      (emacsvox-mc-test--select "red red red" 1 4)
      (emacsvox-mc-test--check 'mc/mark-all-like-this 3 "mark-object")
      (emacsvox-mc-test--check 'mc/mark-all-like-this 3 nil))
    (with-temp-buffer
      (emacsvox-mc-test--select "red\nred\nred" 1 12)
      (emacsvox-mc-test--check 'mc/edit-lines 3 "mark-object"))
    (with-temp-buffer
      (emacsvox-mc-test--select "red red red" 1 12)
      (cl-letf (((symbol-function 'read-from-minibuffer) (lambda (&rest _) "red")))
        (emacsvox-mc-test--check 'mc/mark-all-in-region 3 "mark-object")))))

(ert-deftest emacsvox-multiple-cursors-aborted-search-keeps-native-result ()
  "Declining a search leaves no success sound or count."
  (with-temp-buffer
    (let ((transient-mark-mode t))
      (emacsvox-mc-test--select "red red red" 1 12)
      (cl-letf (((symbol-function 'read-from-minibuffer) (lambda (&rest _) "")))
        (let ((wire (car (emacsvox-test--command-output 'mc/mark-all-in-region))))
          (should-not (string-search "/mark-object." wire))
          (should-not (string-search "cursor" wire))
          (should (= 1 (mc/num-cursors))))))))

(ert-deftest emacsvox-multiple-cursors-remaining-after-failed-skip ()
  "An unsuccessful skip can remove a cursor before the search fails."
  (let ((transient-mark-mode t))
    (dolist (backward '(nil t))
      (with-temp-buffer
        (emacsvox-mc-test--select "red red red" (if backward 9 1) (if backward 12 4))
        (let ((add (if backward 'mc/mark-previous-like-this 'mc/mark-next-like-this))
              (skip (if backward 'mc/skip-to-previous-like-this 'mc/skip-to-next-like-this)))
          (emacsvox-mc-test--check add 2 "mark-object")
          (emacsvox-mc-test--check add 3 "mark-object")
          (let ((err (should-error (emacsvox-test--command-output add) :type 'user-error)))
            (should-not (string-search "remaining" (error-message-string err))))
          (let ((err (should-error (emacsvox-test--command-output skip) :type 'user-error)))
            (should (= 2 (mc/num-cursors)))
            (should (string-search "more matches" (error-message-string err)))
            (should (string-search "2 cursors remaining" (error-message-string err)))))))))

(ert-deftest emacsvox-multiple-cursors-word-and-symbol-selections ()
  "Read one count for each word or symbol command, including nested calls."
  (let ((transient-mark-mode t))
    (dolist (pair '((mc/mark-next-like-this-word mc/mark-previous-like-this-word)
                    (mc/mark-next-like-this-symbol mc/mark-previous-like-this-symbol)
                    (mc/mark-next-word-like-this mc/mark-previous-word-like-this)
                    (mc/mark-next-symbol-like-this mc/mark-previous-symbol-like-this)))
      (dolist (command pair)
        (let ((start (if (eq command (car pair)) 1 9)))
          (with-temp-buffer
            (emacsvox-mc-test--select "red red red" start (+ start 3))
            (emacsvox-mc-test--check command 2 "mark-object")
            (emacsvox-mc-test--check command 2 "select-object" 0)
            (let ((err (should-error (emacsvox-test--command-output command 0)
                                     :type 'user-error)))
              (should (= 1 (mc/num-cursors)))
              (should (string-search "1 cursor remaining" (error-message-string err))))))))
    (dolist (command '(mc/mark-all-words-like-this mc/mark-all-symbols-like-this
                       mc/mark-all-like-this-in-defun mc/mark-all-like-this-dwim
                       mc/mark-all-words-like-this-in-defun
                       mc/mark-all-symbols-like-this-in-defun))
      (with-temp-buffer
        (emacs-lisp-mode)
        (emacsvox-mc-test--select "(defun red () red red)" 8 11)
        (emacsvox-mc-test--check command 3 "mark-object")))))

(provide 'emacsvox-multiple-cursors-tests)
;;; emacsvox-multiple-cursors-tests.el ends here

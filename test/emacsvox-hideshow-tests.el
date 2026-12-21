;;; emacsvox-hideshow-tests.el --- Hideshow advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated Hideshow advice.

;;; Code:

(require 'ert)
(require 'hideshow)
(require 'emacsvox-test-speech)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-hideshow.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(defconst emacsvox-test--hideshow-around-targets
  '(hs-hide-all
    hs-show-all
    hs-hide-block
    hs-show-block
    hs-hide-level
    hs-toggle-hiding
    hs-hide-initial-comment-block)
  "Current Emacs 31 Hideshow targets using direct around advice.")

(ert-deftest emacsvox-hideshow-advice-is-directly-registered ()
  "Hideshow advice is attached directly to current Emacs 31 targets."
  (dolist (target emacsvox-test--hideshow-around-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-around" target))))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target))))
  (should-not (fboundp 'hs-show-region)))

(defun emacsvox-test--hideshow-check (command cue &optional prefix)
  "Run COMMAND with PREFIX and check for exactly the expected fold CUE."
  (let* ((last-nonmenu-event nil)
         (wire (car (emacsvox-test--command-output command prefix))))
    (dolist (sound '("open-object" "close-object" "/progress." "/time."))
      (let ((pos (string-search sound wire)))
        (if (equal sound cue)
            (should (and pos (not (string-search sound wire (1+ pos)))))
          (should-not pos))))
    wire))

(ert-deftest emacsvox-hideshow-blocks-report-only-an-actual-fold ()
  "Ignore disabled mode, one-line blocks and repeated operations."
  (with-temp-buffer
    (emacs-lisp-mode)
    (insert "(defun orchard ()\n  (list 3\n        4))\n(defun red () 23)\n")
    (goto-char (point-min))
    (let ((emacsvox-speak-messages nil))
      (emacsvox-test--hideshow-check 'hs-hide-block nil)
      (hs-minor-mode 1)
      (emacsvox-test--hideshow-check 'hs-hide-block "close-object")
      (should (invisible-p 22))
      (emacsvox-test--hideshow-check 'hs-hide-block nil)
      (emacsvox-test--hideshow-check 'hs-show-block "open-object")
      (should-not (invisible-p 22))
      (emacsvox-test--hideshow-check 'hs-show-block nil)
      (emacsvox-test--hideshow-check 'hs-toggle-hiding "close-object")
      (emacsvox-test--hideshow-check 'hs-toggle-hiding "open-object")
      (goto-char (point-max))
      (forward-line -1)
      (emacsvox-test--hideshow-check 'hs-toggle-hiding nil))))

(ert-deftest emacsvox-hideshow-comments-and-levels ()
  "Confirm only the first change, including a comment and a nested block."
  (with-temp-buffer
    (emacs-lisp-mode)
    (insert ";; Garden\n;; Fruit\n;; Notes\n\n(defun orchard ()\n  (list 3\n        4))\n")
    (goto-char (point-min))
    (hs-minor-mode 1)
    (emacsvox-test--hideshow-check 'hs-hide-initial-comment-block "close-object")
    (emacsvox-test--hideshow-check 'hs-hide-initial-comment-block nil)
    (emacsvox-test--hideshow-check 'hs-show-all "open-object")
    (search-forward "(defun")
    (beginning-of-line)
    (emacsvox-test--hideshow-check 'hs-hide-level "close-object" 1)
    (emacsvox-test--hideshow-check 'hs-hide-level nil 1)))

(ert-deftest emacsvox-hideshow-all-keeps-unrelated-progress ()
  "Leave hook cues alone and report a whole-buffer operation once."
  (with-temp-buffer
    (emacs-lisp-mode)
    (insert "(defun orchard ()\n  (list 3\n        4))\n")
    (goto-char (point-min))
    (hs-minor-mode 1)
    (let* ((emacsvox-speak-messages t)
           (emacsvox-last-message nil)
           (wire (emacsvox-test--hideshow-check 'hs-hide-all "close-object")))
      (should-not (string-search "Hiding all" wire))
      (when (display-graphic-p)
        (should (string-search "Hid all blocks" wire)))
      (emacsvox-test--hideshow-check 'hs-hide-all nil)
      (emacsvox-test--hideshow-check 'hs-show-all "open-object")
      (emacsvox-test--hideshow-check 'hs-show-all nil)
      (let* ((hs-hide-hook
              (list (lambda ()
                      (progress-reporter-done
                       (make-progress-reporter "Separate check" 0 50)))))
             (out (car (emacsvox-test--command-output 'hs-hide-all)))
             (pos (string-search "/time." out)))
        (should (and pos (not (string-search "/time." out (1+ pos)))))))))

(provide 'emacsvox-hideshow-tests)
;;; emacsvox-hideshow-tests.el ends here

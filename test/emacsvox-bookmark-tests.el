;;; emacsvox-bookmark-tests.el --- Bookmark advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated Bookmark advice.

;;; Code:

(require 'ert)
(require 'emacsvox-test-speech)
(require 'bookmark)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-bookmark.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(defconst emacsvox-test--bookmark-after-targets
  '(bookmark-set
    bookmark-yank-word
    bookmark-jump
    bookmark-bmenu-list
    bookmark-bmenu-this-window
    bookmark-bmenu-select
    bookmark-bmenu-delete-backwards
    bookmark-bmenu-1-window
    bookmark-bmenu-2-window
    bookmark-bmenu-switch-other-window
    bookmark-bmenu-edit-annotation
    bookmark-bmenu-delete
    bookmark-bmenu-unmark
    bookmark-edit-annotation-confirm
    bookmark-bmenu-show-annotation
    bookmark-bmenu-show-all-annotations
    bookmark-bmenu-mark
    bookmark-bmenu-backup-unmark)
  "Current Emacs 31 Bookmark targets using direct after advice.")

(ert-deftest emacsvox-bookmark-advice-is-directly-registered ()
  "Bookmark advice is attached once to each current Emacs 31 target."
  (dolist (target emacsvox-test--bookmark-after-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target)))
          (registrations 0))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target))
      (advice-mapc
       (lambda (advice _properties)
         (when (eq advice function)
           (setq registrations (1+ registrations))))
       target)
      (should (= registrations 1)))))

(ert-deftest emacsvox-bookmark-obsolete-targets-are-not-advised ()
  "Bookmark support does not recreate or advise superseded commands."
  (dolist
      (target
       '(bookmark-insert-current-bookmark
         bookmark-insert-current-file-name
         bookmark-bmenu-quit))
    (should-not (fboundp target))
    (should-not
     (fboundp
      (intern (format "emacsvox--advice-%s-after" target)))))
  (should (fboundp 'bookmark-send-edited-annotation))
  (should-not
   (fboundp 'emacsvox--advice-bookmark-send-edited-annotation-after)))

(ert-deftest emacsvox-bookmark-list-feedback-preserves-order ()
  "Listing bookmarks selects the list before speaking its first line."
  (let ((ems--interactive-fn-name 'bookmark-bmenu-list)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'switch-to-buffer)
               (lambda (buffer &rest _)
                 (push (list 'switch buffer) events)))
              ((symbol-function 'emacsvox-speak-line)
               (lambda (&rest _) (push 'line events))))
      (emacsvox--advice-bookmark-bmenu-list-after))
    (should
     (equal
      (nreverse events)
      '((icon open-object) (switch "*Bookmark List*") line)))))

(ert-deftest emacsvox-bookmark-selection-feedback-is-target-aware ()
  "Only the matching Bookmark selection command produces feedback."
  (let ((ems--interactive-fn-name 'bookmark-bmenu-this-window)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-speak-line)
               (lambda (&rest _) (push 'line events))))
      (emacsvox--advice-bookmark-bmenu-select-after)
      (emacsvox--advice-bookmark-bmenu-this-window-after))
    (should
     (equal
      (nreverse events)
      '(line (icon open-object))))))

(ert-deftest emacsvox-bookmark-annotation-feedback-uses-current-command ()
  "Annotation confirmation feedback follows its current Emacs command."
  (let ((ems--interactive-fn-name 'bookmark-edit-annotation-confirm)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-speak-line)
               (lambda (&rest _) (push 'line events))))
      (emacsvox--advice-bookmark-bmenu-edit-annotation-after)
      (emacsvox--advice-bookmark-edit-annotation-confirm-after))
    (should
     (equal
      (nreverse events)
      '((icon task-done) line)))))

(defun emacsvox-test--bookmark-menu (function)
  "Run FUNCTION in a two-entry bookmark list and pass it the target buffer."
  (let* ((path (make-temp-file "Orchard" nil ".txt" "Welcome\nTasty pears\nMore fruit\n"))
         (target (find-file-noselect path))
         (bookmark-default-file (concat path ".marks"))
         (bookmark-save-flag nil) (bookmark-use-annotations nil)
         (bookmark-automatically-show-annotations nil) (bookmark-fringe-mark nil)
         (bookmark-alist nil) (bookmark-alist-modification-count 0)
         (bookmark-sort-flag t)
         (emacsvox-speak-messages t))
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (switch-to-buffer target)
          (forward-line)
          (bookmark-set "Market")
          (bookmark-set-annotation "Market" "Apricot notes\nMore notes\n")
          (forward-line)
          (bookmark-set "Shop")
          (goto-char (point-min))
          (emacsvox-test--command-output 'bookmark-bmenu-list)
          (should (derived-mode-p 'bookmark-bmenu-mode))
          (goto-char (point-min))
          (should (equal "Market" (bookmark-bmenu-bookmark)))
          (funcall function target))
      (dolist (buffer (list target (get-buffer "*Bookmark List*")
                            (get-buffer "*Bookmark Annotation*")))
        (when (buffer-live-p buffer) (kill-buffer buffer)))
      (delete-file path))))

(ert-deftest emacsvox-bookmark-graphical-annotation-reads-only-the-requested-note ()
  "Follow the displayed note, even when the next window contains a draft."
  (skip-unless (display-graphic-p))
  (emacsvox-test--bookmark-menu
   (lambda (_)
     (let ((origin (selected-window)) (draft (generate-new-buffer "Draft")))
       (unwind-protect
           (progn
             (with-current-buffer draft (insert "Private draft"))
             (forward-line)
             (should (equal "Shop" (bookmark-bmenu-bookmark)))
             (emacsvox-test--command-output (key-binding "a"))
             (should (one-window-p))
             (let* ((second (split-window-right))
                    (third (split-window second nil 'below))
                    (display-buffer-alist
                     '(("\\*Bookmark Annotation\\*" (display-buffer-reuse-window)))))
               (set-window-buffer second draft)
               (set-window-buffer third (get-buffer-create "*Bookmark Annotation*"))
               (dolist (active '(t nil t))
                 (goto-char (point-min))
                 (unless active (forward-line))
                 (let* ((out (emacsvox-test--command-output (key-binding "a")))
                        (wire (car out)))
                   (should (eq origin (selected-window)))
                   (should (eq (window-buffer second) draft))
                   (should (eq (window-buffer third) (get-buffer "*Bookmark Annotation*")))
                   (dolist (s (list wire (nth 2 out) (nth 3 out)))
                     (should-not (string-search "Private draft" s))
                     (unless active (should-not (string-search "Apricot" s))))
                   (if active
                       (progn
                         (should (string-search "Apricot notes" wire))
                         (should (string-search "More notes" wire))
                         (should (string-search "/open-object." wire))
                         (should (equal '(bookmark)
                                        (mapcar (lambda (p)
                                                  (plist-get (emacsvox-aural-concrete-plan-context p)
                                                             :module))
                                                (nth 1 out)))))
                     (should-not (string-search "/open-object." wire)))))))
         (kill-buffer draft))))))

(provide 'emacsvox-bookmark-tests)
;;; emacsvox-bookmark-tests.el ends here

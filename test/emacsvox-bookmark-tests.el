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
    bookmark-jump
    bookmark-bmenu-list
    bookmark-bmenu-this-window
    bookmark-bmenu-select
    bookmark-bmenu-delete-backwards
    bookmark-bmenu-1-window
    bookmark-bmenu-2-window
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
  (should (advice-member-p #'emacsvox--advice-bookmark-yank-word-around 'bookmark-yank-word))
  (should (advice-member-p #'emacsvox-bookmark--preview 'bookmark--jump-via))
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
         (bookmark-bmenu-buffer (generate-new-buffer-name "*Test bookmarks*"))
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
          (emacsvox-test--command-output 'list-bookmarks)
          (should (derived-mode-p 'bookmark-bmenu-mode))
          (goto-char (point-min))
          (should (equal "Market" (bookmark-bmenu-bookmark)))
          (funcall function target))
      (dolist (buffer (list target (get-buffer bookmark-bmenu-buffer)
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

(ert-deftest emacsvox-bookmark-graphical-preview-follows-displayed-position ()
  "Control o reads the location in the other window and leaves focus here."
  (skip-unless (display-graphic-p))
  (emacsvox-test--bookmark-menu
   (lambda (target)
     (let* ((origin (selected-window))
            (preview (key-binding (kbd "C-o")))
            (destination (bookmark-get-position "Market")))
       (dolist (blocked '(t nil))
         (let* ((display-buffer-overriding-action
                 (when blocked '(display-buffer-no-window (allow-no-window . t))))
                ;; The command loop restores the selected window's buffer
                ;; between keys. Emacs 30 leaves the target current.
                (out (with-current-buffer (window-buffer origin)
                       (emacsvox-test--command-output preview)))
                (wire (car out))
                (plans (nth 1 out))
                (window (get-buffer-window target)))
           (should (eq origin (selected-window)))
           (should (eq blocked (null window)))
           (should-not (string-search "Market" wire))
           (should (= (length plans) 1))
           (let ((context (emacsvox-aural-concrete-plan-context (car plans))))
             (should (eq 'bookmark (plist-get context :module)))
             (if blocked
                 (progn
                   (should (string-search "No window opened" wire))
                   (should-not (string-search "/open-object." wire)))
               (should (= destination (window-point window)))
               (should (string-search "Tasty pears" wire))
               (should (string-search "/open-object." wire))
               (should (eq 'inspection (plist-get context :occasion)))
               (let ((id (list 'bookmark 'position destination))
                     (record (car (read (nth 2 out)))))
                 (should (equal id (emacsvox-aural-concrete-plan-object-id (car plans))))
                 (should (equal id (emacsvox-aural-presentation-record-object-id record)))
                 (should (equal (buffer-name target)
                                (emacsvox-aural-presentation-record-source-buffer-name record))))))))))))

(ert-deftest emacsvox-bookmark-graphical-selection-reports-the-final-line-once ()
  "Read one landing after each selection, without a stop after the cue."
  (skip-unless (display-graphic-p))
  (emacsvox-test--bookmark-menu
   (lambda (target)
     (let ((use-dialog-box nil) (last-nonmenu-event ?j))
       (dolist (cmd '(bookmark-bmenu-this-window bookmark-bmenu-1-window
                      bookmark-bmenu-2-window bookmark-bmenu-select bookmark-jump))
         (save-window-excursion
           (let* ((jump (eq cmd 'bookmark-jump))
                  (unread-command-events (when jump (append (kbd "M a r k e t RET") '(7))))
                  (out (emacsvox-test--command-output cmd))
                  (plans (cl-remove-if-not
                          (lambda (p) (eq (plist-get (emacsvox-aural-concrete-plan-context p)
                                                     :module) 'bookmark))
                          (nth 1 out)))
                  (wire (car out))
                  (cue (if jump "/large-movement." "/open-object."))
                  (start (string-search cue wire)))
             (should (eq target (window-buffer)))
             (should (= (window-point) (bookmark-get-position "Market")))
             (should start)
             (should-not (string-search "\ns\n" wire start))
             (should (string-search "Tasty pears" wire start))
             (should-not (string-search "Tasty pears" wire
                                        (1+ (string-search "Tasty pears" wire))))
             (should (= (length plans) 1))
             (should (equal '(focus-entered)
                            (plist-get (emacsvox-aural-concrete-plan-facts
                                        (car plans)) :events))))))))))

(ert-deftest emacsvox-bookmark-graphical-list-reads-the-chosen-buffer ()
  "Keep the window on the actual list when its name differs from the default."
  (skip-unless (display-graphic-p))
  (emacsvox-test--bookmark-menu
   (lambda (target)
     (let ((list (current-buffer)))
       (switch-to-buffer target)
       (let* ((out (emacsvox-test--command-output 'bookmark-bmenu-list))
              (wire (car out)) (plans (nth 1 out)))
         (should (eq list (window-buffer)))
         (should (equal "Market" (bookmark-bmenu-bookmark)))
         (should (string-search "Market" wire))
         (should (string-search "/open-object." wire))
         (should (= 1 (length plans)))
         (should (eq 'bookmark (plist-get (emacsvox-aural-concrete-plan-context (car plans))
                                          :module))))))))

(ert-deftest emacsvox-bookmark-graphical-yank-word-reads-the-visible-name ()
  "Keep explicit voice and mask information only on the words inserted."
  (skip-unless (display-graphic-p))
  (dolist (mask '(property overlay))
    (with-temp-buffer
      (insert "Lime " (propertize "Pears" 'invisible t 'personality 'voice-animate)
              " " (propertize "Melon" 'personality 'inaudible))
      (if (eq mask 'overlay)
          (overlay-put (make-overlay 1 5) 'secret t)
        (put-text-property 1 5 'secret t))
      (let ((bookmark-yank-point (point-min)) (bookmark-current-buffer (current-buffer))
            (unread-command-events (list ?\r ?\C-g))
            results text review)
        (minibuffer-with-setup-hook
            (lambda ()
              (setq-local voice-lock-mode t)
              (dotimes (_ 4)
                (push (emacsvox-test--command-output (key-binding (kbd "C-w"))) results))
              (setq text (minibuffer-contents)
                    review (emacsvox-test--command-output 'emacsvox-speak-line)))
          (should (equal "Lime Pears Melon"
                         (read-from-minibuffer "Name: " nil bookmark-minibuffer-read-name-map))))
        (should (equal "Lime Pears Melon" text))
        (should (eq 'voice-animate (get-text-property 5 'personality text)))
        (should (eq 'inaudible (get-text-property 11 'personality text)))
        (should-not (get-text-property 5 'invisible text))
        (should-not (nth 1 (car results)))
        (dolist (out (cons review (cdr results)))
          (let ((wire (car out)))
            (should (string-search "hidden password" wire))
            (should-not (string-search "Melon" wire))
            (dolist (s (list wire (nth 2 out) (nth 3 out)))
              (should-not (string-search "Lime" s)))
            (unless (eq out review)
              (should (= 2 (length (split-string wire "/yank-object\\.")))))
            (unless (eq out (car (last results)))
              (should (string-search "Pears" wire)))))))))

(provide 'emacsvox-bookmark-tests)
;;; emacsvox-bookmark-tests.el ends here

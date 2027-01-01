;;; emacsvox-todo-mode-tests.el --- Todo Mode advice tests -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'ert)
(require 'todo-mode)
(load
 (expand-file-name "../lisp/integrations/emacsvox-todo-mode.el"
                   (file-name-directory (or load-file-name buffer-file-name)))
 nil nil)

(defconst emacsvox-test--todo-navigation-targets
  '(todo-forward-item
    todo-backward-item
    todo-next-item
    todo-previous-item
    todo-forward-category
    todo-backward-category
    todo-jump-to-category))

(ert-deftest emacsvox-todo-advice-is-directly-registered ()
  (dolist
      (target
       (append emacsvox-test--todo-navigation-targets
               '(todo-save todo-quit)))
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp target))
      (should (advice-member-p function target))))
  (should-not (fboundp 'todo-next-category))
  (should-not (fboundp 'todo-previous-category)))

(ert-deftest emacsvox-todo-navigation-feedback-is-target-aware ()
  (let ((ems--interactive-fn-name 'todo-backward-category) events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push icon events)))
              ((symbol-function 'emacsvox-speak-line)
               (lambda () (push 'line events))))
      (emacsvox--advice-todo-forward-category-after)
      (emacsvox--advice-todo-backward-category-after))
    (should (equal (nreverse events) '(select-object line)))))

(ert-deftest emacsvox-todo-lifecycle-feedback-is-target-aware ()
  (let ((ems--interactive-fn-name 'todo-quit) events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push icon events)))
              ((symbol-function 'emacsvox-speak-mode-line)
               (lambda () (push 'mode-line events))))
      (emacsvox--advice-todo-save-after)
      (emacsvox--advice-todo-quit-after))
    (should
     (equal (nreverse events) '(close-object mode-line)))))

(defun emacsvox-todo-test--with-file (groups function)
  "Run FUNCTION in a private Todo file with categories and items in GROUPS."
  (let* ((todo-directory (file-name-as-directory (make-temp-file "emacsvox-todo" t)))
         (file (expand-file-name "Tasks.todo" todo-directory))
         (todo-global-current-todo-file file)
         (todo-files-function (lambda (&rest _) (list file)))
         (todo-skip-archived-categories nil)
         (todo-highlight-item nil)
         (todo-show-first 'first)
         (todo-add-item-if-new-category nil)
         (todo-show-with-done nil)
         (emacsvox-speak-messages nil)
         (make-backup-files nil)
         (auto-save-default nil)
         (date (calendar-date-string '(1 2 2027) t t))
         (counts (mapcar (lambda (group)
                           (cons (car group) (vector (length (cdr group)) 0 0 0)))
                         groups))
         buffer)
    (unwind-protect
        (save-window-excursion
          (with-temp-file file
            (prin1 counts (current-buffer))
            (insert "\n")
            (dolist (group groups)
              (insert todo-category-beg (car group) "\n")
              (dolist (item (cdr group))
                (insert todo-nondiary-start date todo-nondiary-end " " item "\n"))
              (insert "\n" todo-category-done "\n")))
          (setq buffer (find-file-noselect file))
          (switch-to-buffer buffer)
          (todo-mode)
          (setq-local todo-current-todo-file file
                      todo-category-number 1
                      todo-categories (todo-make-categories-list))
          (todo-category-select)
          (goto-char (point-min))
          (funcall function))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (set-buffer-modified-p nil)
          (kill-buffer)))
      (delete-directory todo-directory t))))

(ert-deftest emacsvox-todo-navigation-stops-if-every-category-is-skipped ()
  "Keep the current category when no unarchived items are available."
  (emacsvox-todo-test--with-file
   '(("Fruit") ("Flowers"))
   (lambda ()
     (dolist (entry todo-categories) (aset (cdr entry) 3 1))
     (todo-update-categories-sexp)
     (let ((todo-skip-archived-categories t)
           (start (point))
           (count (symbol-function 'todo-get-count)))
       (dolist (command '(todo-forward-category todo-backward-category))
         (let ((calls 0))
           ;; Bound the native loop if a later change reintroduces it.
           (cl-letf (((symbol-function 'todo-get-count)
                      (lambda (&rest args)
                        (when (> (cl-incf calls) 24) (error "Category search did not stop"))
                        (apply count args))))
             (should-error (call-interactively command) :type 'user-error))
           (should (= (point) start))
           (should (equal "Fruit" (todo-current-category)))))
       (aset (cdadr todo-categories) 3 0)
       (call-interactively #'todo-forward-category)
       (should (equal "Flowers" (todo-current-category)))
       (let ((todo-skip-archived-categories nil))
         (call-interactively #'todo-backward-category)
         (should (equal "Fruit" (todo-current-category))))))))

(ert-deftest emacsvox-todo-empty-numbering-keeps-the-view ()
  "Numbering an empty category gives an explanation instead of an overlay error."
  (emacsvox-todo-test--with-file
   '(("Empty") ("Fruit" "Pears"))
   (lambda ()
     (let ((here (point)))
       (should-error (call-interactively #'todo-toggle-prefix-numbers) :type 'user-error)
       (should (= here (point)))
       (should (equal "Empty" (todo-current-category))))
     (todo-forward-category)
     (let ((prefix (overlay-get (todo-get-overlay 'prefix) 'before-string)))
       (call-interactively #'todo-toggle-prefix-numbers)
       (should-not (equal prefix (overlay-get (todo-get-overlay 'prefix) 'before-string)))))))

(provide 'emacsvox-todo-mode-tests)

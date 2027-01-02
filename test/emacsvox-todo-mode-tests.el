;;; emacsvox-todo-mode-tests.el --- Todo Mode advice tests -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'ert)
(require 'todo-mode)
(require 'emacsvox-test-speech)
(load
 (expand-file-name "../lisp/integrations/emacsvox-todo-mode.el"
                   (file-name-directory (or load-file-name buffer-file-name)))
 nil nil)

(defun emacsvox-todo-test--with-file (groups function)
  "Run FUNCTION in a private Todo file with categories and items in GROUPS."
  (let* ((todo-directory (file-name-as-directory (make-temp-file "emacsvox-todo" t)))
         (file (expand-file-name "Tasks.todo" todo-directory))
         (todo-global-current-todo-file file)
         (archive (expand-file-name "Tasks.toda" todo-directory))
         (todo-archives nil)
         (todo-visited nil)
         (todo-descending-counts nil)
         (todo-categories-buffer (generate-new-buffer-name "*Test Todo Categories*"))
         (todo-files-function
          (lambda (&optional archived &rest _)
            (if archived (and (file-exists-p archive) (list archive)) (list file))))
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
      (dolist (visiting (list buffer (get-file-buffer archive)
                              (get-buffer todo-categories-buffer)))
        (when (buffer-live-p visiting)
          (with-current-buffer visiting
            (set-buffer-modified-p nil)
            (kill-buffer))))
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

(defun emacsvox-todo-test--protect-item (overlay)
  "Mark two words in the next item with text or OVERLAY protection."
  (save-excursion
    (pcase-dolist (entry '(("Pears" secret t) ("Mute" personality inaudible)))
      (search-forward (car entry))
      (let ((start (- (point) (length (car entry)))))
        (if overlay
            (overlay-put (make-overlay start (point)) (cadr entry) (caddr entry))
          (with-silent-modifications
            (put-text-property start (point) (cadr entry) (caddr entry))))))))

(defun emacsvox-todo-test--check-items (protected)
  "Check that only the item at index PROTECTED keeps its speech marks."
  (save-restriction
    (widen)
    (goto-char (point-min))
    (dotimes (index 2)
      (search-forward "Pears")
      (let ((out (emacsvox-test--command-output #'emacsvox-speak-line)))
        (if (= index protected)
            (progn
              (emacsvox-test--check-live-only out "Pears")
              (should-not (string-search "Mute" (car out))))
          (should (string-search "Pears" (nth 2 out)))
          (should (string-search "Mute" (car out))))))
    (should-not (search-forward "Pears" nil t))))

(ert-deftest emacsvox-todo-item-moves-keep-the-right-copy-private ()
  "Move one of two identical tasks and check live speech and records."
  (dolist (command '(todo-lower-item-priority todo-raise-item-priority
                     todo-set-item-priority todo-item-done todo-move-item))
    (dolist (overlay '(nil t))
      (ert-info ((format "%s overlay %s" command overlay))
        (emacsvox-todo-test--with-file
         '(("Orchard" "Pears Mute" "Pears Mute") ("Garden"))
         (lambda ()
           (let ((voice-lock-mode t)
                 (file buffer-file-name))
             (when (eq command 'todo-raise-item-priority) (todo-next-item))
             (emacsvox-todo-test--protect-item overlay)
             (cl-letf (((symbol-function 'todo-read-category)
                        (lambda (&rest _) (cons "Garden" file))))
               (emacsvox-test--command-output
                command (and (eq command 'todo-set-item-priority) 2)))
             (emacsvox-todo-test--check-items
              (if (eq command 'todo-raise-item-priority) 0 1)))))))))

(ert-deftest emacsvox-todo-marked-items-keep-individual-speech-marks ()
  "Preserve each copy separately when completing multiple identical tasks."
  (emacsvox-todo-test--with-file
   '(("Orchard" "Pears Mute" "Pears Mute" "Cherries"))
   (lambda ()
     (let ((voice-lock-mode t))
       (emacsvox-todo-test--protect-item t)
       (emacsvox-test--command-output #'todo-toggle-mark-item 2)
       (emacsvox-test--command-output #'todo-item-done)
       (should (= 2 (todo-get-count 'done)))
       (emacsvox-todo-test--check-items 0)))))

(ert-deftest emacsvox-todo-restored-items-keep-separate-speech-marks ()
  "Keep speech marks on each task when restoring it with or without a comment."
  (dolist (marked '(nil t))
    (dolist (omit '(nil t))
      (ert-info ((format "Marked %s omit %s" marked omit))
        (emacsvox-todo-test--with-file
         '(("Orchard" "Pears Mute\n  continued" "Pears Mute\n  continued" "Plums"))
         (lambda ()
           (let ((voice-lock-mode t)
                 (todo-undo-item-omit-comment omit))
             (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "Ripe")))
               (todo-item-done t)
               (when marked (todo-item-done t)))
             (todo-toggle-view-done-items)
             (goto-char (point-min))
             (re-search-forward todo-done-string-start)
             (save-excursion
               (when marked (re-search-forward todo-done-string-start))
               (emacsvox-todo-test--protect-item marked))
             (when marked (todo-toggle-mark-item 2))
             (cl-letf (((symbol-function 'read-from-minibuffer)
                        (lambda (&rest _) "1")))
               (emacsvox-test--command-output #'todo-item-undone))
             (should (= (todo-get-count 'todo) 3))
             (should (zerop (todo-get-count 'done)))
             (should (= (count-matches "continued" (point-min) (point-max)) 2))
             (should (= (count-matches "Ripe" (point-min) (point-max))
                        (cond (omit 0) (marked 2) (t 1))))
             (emacsvox-todo-test--check-items (if marked 1 0)))))))))

(defun emacsvox-todo-test--show-pair ()
  "Complete two tasks and place point on the first completed task."
  (todo-toggle-mark-item 2)
  (todo-item-done)
  (todo-toggle-view-done-items)
  (goto-char (point-min))
  (re-search-forward todo-done-string-start))

(defun emacsvox-todo-test--archive (all)
  "Archive completed tasks with prefix ALL and visit the first archived task."
  (let ((archive (concat (file-name-sans-extension buffer-file-name) ".toda")))
    (cl-letf (((symbol-function 'todo-y-or-n-p) (lambda (&rest _) t)))
      (emacsvox-test--command-output #'todo-archive-done-item all))
    (switch-to-buffer (get-file-buffer archive))
    (goto-char (point-min))
    (re-search-forward todo-done-string-start)))

(ert-deftest emacsvox-todo-archive-marks-expire-with-the-items ()
  "After restoring one marked item, restore the next item without marking it."
  (let ((todo-categories-with-marks nil))
    (emacsvox-todo-test--with-file
     '(("Orchard" "Pears" "Apples" "Plums"))
     (lambda ()
       (let ((source (current-buffer)))
         (emacsvox-todo-test--show-pair)
         (emacsvox-todo-test--archive '(4))
         (let ((archive (current-buffer)))
           (todo-toggle-mark-item 1)
           (should-not (default-value 'todo-categories-with-marks))
           (emacsvox-test--command-output #'todo-unarchive-items)
           (should (eq source (current-buffer)))
           (should (= 1 (todo-get-count 'done)))
           (switch-to-buffer archive)
           (should-not todo-categories-with-marks)
           (goto-char (point-min))
           (re-search-forward todo-done-string-start)
           (emacsvox-test--command-output #'todo-unarchive-items)
           (should (eq source (current-buffer)))
           (should (= 2 (todo-get-count 'done)))
           (should (zerop (todo-get-count 'archived)))))))))

(ert-deftest emacsvox-todo-archive-round-trip-keeps-speech-marks ()
  "Check individual, selected and whole-category moves in both directions."
  (dolist (kind '(single marked all))
    (ert-info ((format "Selection %s" kind))
      (emacsvox-todo-test--with-file
       '(("Orchard" "Pears Mute" "Pears Mute" "Plums") ("Garden" "Limes"))
       (lambda ()
         (let ((voice-lock-mode t)
               (source (current-buffer)))
           (emacsvox-todo-test--show-pair)
           (emacsvox-todo-test--protect-item t)
           (when (eq kind 'marked) (todo-toggle-mark-item 2))
           (when (eq kind 'all) (todo-toggle-view-done-items))
           (emacsvox-todo-test--archive (and (eq kind 'all) '(4)))
           (should (eq major-mode 'todo-archive-mode))
           (should (= (todo-get-count 'done) (if (eq kind 'single) 1 2)))
           (let ((out (emacsvox-test--command-output #'emacsvox-speak-line)))
             (emacsvox-test--check-live-only out "Pears")
             (should-not (string-search "Mute" (car out))))
           (unless (eq kind 'single) (todo-toggle-mark-item 2))
           (emacsvox-test--command-output #'todo-unarchive-items)
           (should (eq source (current-buffer)))
           (should (= 2 (todo-get-count 'done)))
           (should (zerop (todo-get-count 'archived)))
           (emacsvox-todo-test--check-items 0)))))))

(ert-deftest emacsvox-todo-items-report-only-real-moves-and-visible-dates ()
  "Read visible item text once and give no movement cue at a boundary."
  (emacsvox-todo-test--with-file
   '(("Orchard" "Apples" "Pears Mute"))
   (lambda ()
     (let ((voice-lock-mode t))
       (should-not (cadr (emacsvox-test--command-output #'todo-previous-item)))
       (todo-next-item)
       (emacsvox-todo-test--protect-item t)
       (todo-previous-item)
       (todo-toggle-item-header)
       (dolist (command '(todo-next-item emacsvox-speak-line))
         (let ((out (emacsvox-test--command-output command)))
           (emacsvox-test--check-live-only out "Pears")
           (should-not (string-search "Mute" (car out)))
           (should-not (string-search "2027" (car out)))
           (should (= 1 (length (cadr out))))))
       (todo-toggle-item-header)
       (should (string-search "2027" (car (emacsvox-test--command-output
                                           #'emacsvox-speak-line))))
       (should (string-search "select-object"
                              (car (emacsvox-test--command-output #'todo-next-item))))
       (should (eobp))
       (should-not (cadr (emacsvox-test--command-output #'todo-next-item)))))))

(ert-deftest emacsvox-todo-category-navigation-includes-the-destination ()
  "Read the destination even in an empty category, keeping names private."
  (emacsvox-todo-test--with-file
   '(("Orchard" "Apples") ("Peach" "Limes") ("Bare"))
   (lambda ()
     (save-excursion
       (save-restriction
         (widen)
         (search-forward "Peach")
         (overlay-put (make-overlay (- (point) 5) (point)) 'secret t)))
     (let ((file buffer-file-name))
       (cl-letf (((symbol-function 'todo-read-category)
                  (lambda (&rest _) (cons "Peach" file))))
         (dolist (command '(todo-forward-category todo-backward-category todo-jump-to-category))
           (let ((out (emacsvox-test--command-output command)))
             (emacsvox-test--check-live-only out "Peach")
             (should (string-search "Limes" (car out)))
             (should (= 1 (length (cadr out)))))
           (let ((out (emacsvox-test--command-output #'todo-forward-category)))
             (should (string-search "Bare" (car out)))
             (should (= 1 (length (cadr out)))))))))))

(ert-deftest emacsvox-todo-cross-file-jump-reads-the-visible-task ()
  "Identify the new category and task when Todo restores the calling buffer."
  (emacsvox-todo-test--with-file
   '(("Garden" "Limes"))
   (lambda ()
     (let ((target (current-buffer)) (file buffer-file-name))
       (emacsvox-todo-test--with-file
        '(("Orchard" "Apples"))
        (lambda ()
          (cl-letf (((symbol-function 'todo-read-category)
                     (lambda (&rest _) (cons "Garden" file))))
            (let ((out (emacsvox-test--command-output #'todo-jump-to-category)))
              (should (eq target (window-buffer)))
              (should (string-search "Garden" (car out)))
              (should (string-search "Limes" (car out)))
              (should-not (string-search "Apples" (car out)))))))))))

(defun emacsvox-todo-test--protect-heading (name)
  "Protect the category heading NAME without marking the file's index."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (point-min))
      (search-forward (concat todo-category-beg name))
      (overlay-put (make-overlay (- (point) (length name)) (point)) 'secret t))))

(ert-deftest emacsvox-todo-table-copies-marks-from-the-correct-heading ()
  "Keep a protected name out of row records after sorting and redrawing."
  (emacsvox-todo-test--with-file
   '(("Orchard" "Peach") ("Peach" "Limes") ("Bare"))
   (lambda ()
     (emacsvox-todo-test--protect-heading "Peach")
     (todo-show-categories-table)
     (dolist (sort '(nil todo-sort-categories-by-todo
                     todo-sort-categories-alphabetically-or-numerically))
       (when sort (funcall sort))
       (goto-char (point-min))
       (search-forward "Peach")
       (let ((out (emacsvox-test--command-output #'emacsvox-speak-line)))
         (emacsvox-test--check-live-only out "Peach")
         (should (string-search "1" (nth 2 out))))))))

(ert-deftest emacsvox-todo-table-focus-and-activation-read-one-destination ()
  "Read just the selected heading, a complete category row and its task."
  (emacsvox-todo-test--with-file
   '(("Orchard" "Apples") ("Peach" "Limes") ("Bare"))
   (lambda ()
     (let ((source (current-buffer)))
       (emacsvox-todo-test--protect-heading "Peach")
       (let ((out (emacsvox-test--command-output #'todo-show-categories-table)))
         (should (string-search "Category" (car out)))
         (should-not (string-search "Diary" (car out))))
       (let ((out (emacsvox-test--command-output #'todo-next-button)))
         (should (string-search "Todo" (car out)))
         (should-not (string-search "Category" (car out))))
       (should (string-search "Category"
                              (car (emacsvox-test--command-output #'todo-previous-button))))
       (let ((out (emacsvox-test--command-output #'todo-next-button 6)))
         (emacsvox-test--check-live-only out "Peach")
         (should (string-search "2" (nth 2 out))))
       (dolist (command '(todo-lower-category todo-raise-category))
         (let ((out (emacsvox-test--command-output command)))
           (emacsvox-test--check-live-only out "Peach")
           (should (= 1 (length (cadr out))))))
       (let ((out (emacsvox-test--command-output #'push-button)))
         (should (eq source (window-buffer)))
         (emacsvox-test--check-live-only out "Peach")
         (should (string-search "Limes" (car out)))
         (should (= 1 (length (cadr out)))))))))

(ert-deftest emacsvox-todo-save-and-quit-confirm-changes-only ()
  "Confirm a real write and window dismissal.  A no-op stays quiet."
  (emacsvox-todo-test--with-file
   '(("Orchard" "Apples" "Limes"))
   (lambda ()
     (let ((tasks (current-buffer)) (file buffer-file-name))
       (should-not (cadr (emacsvox-test--command-output #'todo-save)))
       (todo-item-done)
       (should (buffer-modified-p))
       (should (string-search "save-object" (car (emacsvox-test--command-output #'todo-save))))
       (should-not (buffer-modified-p))
       (with-temp-buffer
         (insert-file-contents file)
         (should (re-search-forward todo-done-string-start nil t)))
       (should-not (cadr (emacsvox-test--command-output #'todo-save)))
       (cl-letf (((symbol-function 'quit-window) #'ignore))
         (should-not (cadr (emacsvox-test--command-output #'todo-quit))))
       (should (eq tasks (window-buffer)))
       (let ((out (emacsvox-test--command-output #'todo-quit)))
         (should-not (eq tasks (window-buffer)))
         (should (string-search "close-object" (car out)))
         (should-not (string-search "save-object" (car out))))))))

(ert-deftest emacsvox-todo-marks-count-both-directions-and-read-the-next-item ()
  "Include changes that cancel out in the total, and skip unchanged selections."
  (emacsvox-todo-test--with-file
   '(("Orchard" "Apples" "Pears Mute" "Plums"))
   (lambda ()
     (let ((voice-lock-mode t))
       (emacsvox-todo-test--protect-item t)
       (let ((out (emacsvox-test--command-output #'todo-toggle-mark-item)))
         (should (string-search "mark-object" (car out)))
         (emacsvox-test--check-live-only out "Pears")
         (should-not (string-search "Mute" (car out)))
         (should (= 1 (length (cadr out)))))
       (todo-previous-item)
       (let ((out (emacsvox-test--command-output #'todo-toggle-mark-item 2)))
         (should (string-search "1 marked, 1 unmarked" (nth 2 out)))
         (should (string-search "Plums" (car out)))
         (should (= 1 (length (cadr out)))))
       (should (string-search "2 marked" (nth 2 (emacsvox-test--command-output
                                                 #'todo-mark-category))))
       (should-not (cadr (emacsvox-test--command-output #'todo-mark-category)))
       (let ((out (emacsvox-test--command-output #'todo-unmark-category)))
         (should (string-search "3 unmarked" (nth 2 out)))
         (should (string-search "deselect-object" (car out))))
       (should-not (cadr (emacsvox-test--command-output #'todo-unmark-category)))))))

(ert-deftest emacsvox-todo-toggles-report-actual-display-changes ()
  "Use the visible setting, including when the heading or first task is marked."
  (emacsvox-todo-test--with-file
   '(("Orchard" "Pears" "Apples"))
   (lambda ()
     (should-not (cadr (emacsvox-test--command-output #'todo-toggle-view-done-items)))
     (dolist (command '(todo-toggle-item-header todo-toggle-prefix-numbers
                        todo-toggle-item-highlighting))
       (let ((first (emacsvox-test--command-output command))
             (second (emacsvox-test--command-output command)))
         (should (= 1 (length (cadr first))))
         (should (= 1 (length (cadr second))))
         (should (string-search (if (eq command 'todo-toggle-item-highlighting)
                                    "/on.ogg" "/off.ogg") (car first)))
         (should (string-search (if (eq command 'todo-toggle-item-highlighting)
                                    "/off.ogg" "/on.ogg") (car second)))))
     (todo-toggle-mark-item 1)
     (let* ((prefix (save-excursion (goto-char (point-min)) (todo-get-overlay 'prefix)))
            (before (overlay-get prefix 'before-string))
            (out (emacsvox-test--command-output #'todo-toggle-prefix-numbers)))
       (when (equal before (overlay-get prefix 'before-string))
         (should-not (cadr out))))
     (todo-item-done)
     (dolist (command '(todo-toggle-view-done-items todo-toggle-view-done-only))
       (should (string-search "/on.ogg" (car (emacsvox-test--command-output command))))
       (should (string-search "/off.ogg" (car (emacsvox-test--command-output command))))))))

(ert-deftest emacsvox-todo-edit-prompt-keeps-private-and-muted-words ()
  "Edit a task in both minibuffer forms and read the saved text."
  (skip-unless (display-graphic-p))
  (dolist (key '(?e ?h))
    (emacsvox-todo-test--with-file
     '(("Orchard" "Pears Mute" "Pears Mute"))
     (lambda ()
       (let ((voice-lock-mode t)
             (inhibit-message nil)
             (minibuffer-history nil)
             (unread-command-events (list 13)))
         (emacsvox-todo-test--protect-item t)
         (cl-letf (((symbol-function 'read-key) (lambda (&rest _) key)))
           (let ((out (minibuffer-with-setup-hook
                          (lambda () (goto-char (point-max)) (insert " ripe"))
                        (emacsvox-test--command-output #'todo-edit-item))))
             (emacsvox-test--check-live-only out "Pears")
             (should-not (string-search "Mute" (car out)))))
         (should (string-search "Pears Mute ripe" (buffer-string)))
         (emacsvox-todo-test--check-items 0))))))

(ert-deftest emacsvox-todo-copy-item-keeps-marks-on-both-copies ()
  "Check speech in the original item and in the inserted copy."
  (emacsvox-todo-test--with-file
   '(("Orchard" "Pears Mute" "Plums"))
   (lambda ()
     (let ((voice-lock-mode t) (current-prefix-arg 2))
       (emacsvox-todo-test--protect-item t)
       (todo-insert-item--basic nil nil nil nil 'copy)
       (goto-char (point-min))
       (dotimes (_ 2)
         (search-forward "Pears")
         (let ((out (emacsvox-test--command-output #'emacsvox-speak-line)))
           (emacsvox-test--check-live-only out "Pears")
           (should-not (string-search "Mute" (car out)))))
       (should-not (search-forward "Pears" nil t))))))

(provide 'emacsvox-todo-mode-tests)

;;; emacsvox-feeds-tests.el --- Feed archives and the reader -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'emacsvox-test-speech)
(require 'emacsvox-feeds)

(ert-deftest emacsvox-feeds-archive-respects-an-open-file ()
  "Decline a save over a draft and keep the editor open after a real save."
  (let* ((original ";; Orchard\n")
         (emacsvox-feeds-archive-file (make-temp-file "feeds-" nil ".el" original))
         (editor (find-file-noselect emacsvox-feeds-archive-file))
         (emacsvox-feeds '(("Apples" "https://example.invalid/feed" rss)))
         (emacsvox-speak-messages t)
         (emacsvox-last-message nil)
         (make-backup-files nil))
    (unwind-protect
        (progn
          (with-current-buffer editor (insert ";; Draft\n"))
          (let ((wire (car (emacsvox-test--command-output
                            #'emacsvox-feeds-archive-feeds))))
            (should-not (string-search "save-object" wire))
            (when (display-graphic-p)
              (should (string-search "has unsaved edits" wire))))
          (with-current-buffer editor
            (should (buffer-modified-p))
            (should (equal (buffer-string) (concat ";; Draft\n" original))))
          (with-temp-buffer
            (insert-file-contents emacsvox-feeds-archive-file)
            (should (equal original (buffer-string))))
          (with-current-buffer editor (revert-buffer t t))
          (should (string-search
                   "save-object"
                   (car (emacsvox-test--command-output #'emacsvox-feeds-archive-feeds))))
          (should (buffer-live-p editor))
          (should-not (buffer-modified-p editor))
          (with-temp-buffer
            (insert-file-contents emacsvox-feeds-archive-file)
            (should (equal emacsvox-feeds (read (current-buffer))))))
      (when (buffer-live-p editor)
        (with-current-buffer editor (set-buffer-modified-p nil))
        (kill-buffer editor))
      (delete-file emacsvox-feeds-archive-file))))

(ert-deftest emacsvox-feeds-restore-keeps-the-editor-and-refreshes-the-cache ()
  "Read the archive from the start without moving or closing its editor."
  (let* ((url "https://example.invalid/fresh")
         (old "https://example.invalid/old")
         (fresh (list "Fruit" url 'rss))
         (emacsvox-feeds-archive-file
          (make-temp-file "feeds-" nil ".el" (prin1-to-string (list fresh))))
         (editor (find-file-noselect emacsvox-feeds-archive-file))
         (emacsvox-feeds-feeds-table (make-hash-table :test #'equal))
         (emacsvox-feeds nil))
    (unwind-protect
        (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) nil)))
          (dolist (command '(emacsvox-feeds-fastload-feeds emacsvox-feeds-restore-feeds))
            (setq emacsvox-feeds (list (list "Old" old 'rss)))
            (clrhash emacsvox-feeds-feeds-table)
            (emacsvox-feeds-cache-feeds)
            (with-current-buffer editor
              (goto-char 3)
              (narrow-to-region (point) (point-max)))
            (call-interactively command)
            (should (equal emacsvox-feeds (list fresh)))
            (should (equal (emacsvox-feeds-added-p url) fresh))
            (should-not (emacsvox-feeds-added-p old))
            (with-current-buffer editor
              (should (= (point-min) (point) 3))
              (widen))))
      (when (buffer-live-p editor) (kill-buffer editor))
      (delete-file emacsvox-feeds-archive-file))))

(ert-deftest emacsvox-feeds-index-preserves-the-original-url ()
  "Index by plain URL without stripping marks used by the reader."
  (let* ((url (concat "https://example.invalid/"
                      (propertize "Pears" 'secret t)
                      (propertize "Mint" 'personality 'inaudible)))
         (feed (list "Orchard" url 'rss))
         (emacsvox-feeds-feeds-table (make-hash-table :test #'equal)))
    (emacsvox-feeds-cache-feeds (list feed))
    (let ((saved (cadr (emacsvox-feeds-added-p (substring-no-properties url)))))
      (should (get-text-property (string-search "Pears" saved) 'secret saved))
      (should (eq 'inaudible
                  (get-text-property (string-search "Mint" saved) 'personality saved))))))

(ert-deftest emacsvox-feeds-archive-round-trips-reader-marks ()
  "Keep explicit marks without saving references to the source buffer."
  (let* ((emacsvox-feeds-archive-file (make-temp-file "feeds-" nil ".el"))
         (emacsvox-feeds-feeds-table (make-hash-table :test #'equal))
         (url (concat (propertize "https://example.invalid/" 'origin (current-buffer))
                      (propertize "Pears" 'secret t)
                      (propertize "Mint" 'personality 'inaudible)))
         (emacsvox-feeds (list (list "Trees" url 'atom)
                               (list "Fruit" "https://example.invalid/feed" 'rss)))
         (make-backup-files nil))
    (unwind-protect
        (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) nil)))
          (emacsvox-test--command-output #'emacsvox-feeds-archive-feeds)
          (should (eq (get-text-property 0 'origin url) (current-buffer)))
          (setq emacsvox-feeds nil)
          (emacsvox-feeds-fastload-feeds)
          (should (equal (mapcar #'car emacsvox-feeds) '("Trees" "Fruit")))
          (let ((saved (cadr (emacsvox-feeds-added-p url))))
            (should (equal saved url))
            (should-not (get-text-property 0 'origin saved))
            (should-not (string-search "Pears" (emacsvox-aural--mask-passwords saved)))
            (should (eq 'inaudible
                        (get-text-property (string-search "Mint" saved) 'personality saved))))
          (emacsvox-feeds-restore-feeds)
          (should (equal (mapcar #'car emacsvox-feeds) '("Fruit" "Trees"))))
      (delete-file emacsvox-feeds-archive-file))))

(provide 'emacsvox-feeds-tests)
;;; emacsvox-feeds-tests.el ends here

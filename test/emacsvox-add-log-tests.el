;;; emacsvox-add-log-tests.el --- ChangeLog speech tests -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'add-log)
(require 'log-edit)
(require 'emacsvox-test-speech)
(require 'emacsvox-compile)

(load (expand-file-name "../lisp/integrations/emacsvox-add-log.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-add-log-visits-and-misses ()
  "Read the actual source window once, keeping failed searches distinct."
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (change-log-mode)
      (let* ((dir (make-temp-file "change-log-test" t))
             (default-directory (file-name-as-directory dir))
             (file (expand-file-name "Pears.el"))
             (source (current-buffer)) (last-command nil)
             (enable-local-variables nil) (vc-handled-backends nil)
             (next-error-last-buffer source) (next-error-highlight nil)
             (next-error-highlight-no-select nil) (change-log-find-window nil)
             (change-log-find-head nil) (change-log-find-tail nil)
             (emacsvox-speak-messages t) (inhibit-message nil))
        (unwind-protect
            (progn
              (with-temp-file file
                (insert ";; Header\n\n(defun pick-fruit () 1)\n(defun juice-fruit () 2)\n"))
              (insert "2026-01-01  Test  <tester@example.invalid>\n\n"
                      "\t* Pears.el (pick-fruit): Pick.\n\t(juice-fruit): Squeeze.\n"
                      "\t* Pears.el (Apricot): Lost.\n\t* Plum.el: Gone.\n")
              (goto-char (point-min))
              (while (re-search-forward (rx (or "Pears" "Apricot" "Plum")) nil t)
                (overlay-put (make-overlay (match-beginning 0) (point)) 'secret t))
              (pcase-dolist
                  (`(,needle ,command ,expected ,preview)
                   '(("Pears" change-log-find-file "Header")
                     ("pick-fruit" change-log-goto-source "pick-fruit" t)
                     ("juice-fruit" change-log-goto-source "juice-fruit" t)
                     ("2026" change-log-next-error "pick-fruit")
                     ("2026" next-error "pick-fruit")
                     ("2026" next-error-no-select "pick-fruit" t)))
                (switch-to-buffer source)
                (goto-char (point-min))
                (search-forward needle)
                (let* ((out (emacsvox-test--command-output command))
                       (wire (car out)))
                  (should (= 1 (length (cadr out))))
                  (should (string-search expected wire))
                  (should (string-search (if preview "/select-object." "/large-movement.") wire))
                  (should (eq (window-buffer) (if preview source (get-file-buffer file))))
                  (should-not (string-search "Pears" (prin1-to-string (cdr out))))))
              (dolist (command '(change-log-goto-source next-error change-log-find-file))
                (switch-to-buffer source)
                (goto-char (point-min))
                (let ((missing (if (eq command 'change-log-find-file) "Plum" "Apricot"))
                      (emacsvox-last-message nil))
                  (search-forward missing)
                  (backward-char)
                  (let ((out (emacsvox-test--command-output command)))
                    (should (eq source (window-buffer)))
                    (should-not (string-match-p "juice-fruit\\|pick-fruit" (car out)))
                    (should-not (string-search "/large-movement." (car out)))
                    (should-not (string-search "/select-object." (car out)))
                    (when (display-graphic-p)
                      (emacsvox-test--check-live-only out missing)
                      (unless (equal missing "Plum")
                        (emacsvox-test--check-live-only out "Pears")))))))
          (when-let* ((buffer (get-file-buffer file))) (kill-buffer buffer))
          (delete-directory dir t))))))

(ert-deftest emacsvox-add-log-comment-history ()
  "Read just the inserted comment, including a marked second line."
  (with-temp-buffer
    (change-log-mode)
    (insert "\t* Absent.el: ")
    (let ((log-edit-comment-ring (make-ring 3)) (log-edit-comment-ring-index nil)
          (emacsvox-speak-messages t) (inhibit-message nil) (last-command nil))
      (ring-insert log-edit-comment-ring "Lime juice")
      (ring-insert log-edit-comment-ring (concat "Pick\n" (propertize "Peach" 'secret t)))
      (dolist (cmd '(add-log-edit-prev-comment add-log-edit-prev-comment
                     add-log-edit-next-comment))
        (let ((out (emacsvox-test--command-output cmd)))
          (should (= 1 (length (cadr out))))
          (should-not (string-match-p "Absent\\|Indenting\\|Comment [12]" (car out)))
          (if (looking-back "juice" (mark))
              (should (string-search "Lime" (car out)))
            (should (string-search "Pick" (car out)))
            (emacsvox-test--check-live-only out "Peach")))
        (setq last-command cmd)))))

(provide 'emacsvox-add-log-tests)
;;; emacsvox-add-log-tests.el ends here

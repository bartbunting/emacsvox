;;; emacsvox-devdocs-tests.el --- DevDocs advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'package)
(package-initialize)
(require 'ert-x)
(require 'emacsvox-test-speech)
(require 'devdocs)
(load (expand-file-name "../lisp/integrations/emacsvox-devdocs.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-devdocs-advice-is-current-and-direct ()
  "Current DevDocs targets use native advice directly."
  (dolist (target emacsvox-devdocs--advice-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-devdocs-feedback-is-target-aware ()
  "Only the matching interactive DevDocs command speaks."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (devdocs-mode)
      (let ((ems--interactive-fn-name 'devdocs-next-entry)
            events)
        (cl-letf (((symbol-function 'emacsvox-icon)
                   (lambda (icon) (push icon events)))
                  ((symbol-function 'emacsvox-speak-line)
                   (lambda () (push 'line events))))
          (emacsvox--advice-devdocs-previous-entry-after)
          (emacsvox--advice-devdocs-next-entry-after))
        (should (equal (nreverse events) '(open-object line)))))))

(ert-deftest emacsvox-devdocs-lookup-reads-the-displayed-entry ()
  "A lookup can display a fragment while leaving focus in the source."
  (skip-unless (libxml-available-p))
  (skip-when (get-buffer "*devdocs*"))
  (ert-with-temp-directory dir
    (let* ((devdocs-data-dir dir)
           (devdocs-window-select nil)
           (emacsvox-speak-messages nil)
           (doc '((slug . "garden") (name . "Garden") (type . "test")))
           (entry `((doc . ,doc) (name . "Pear") (path . "tree#fruit"))))
      (make-directory (expand-file-name "garden" dir))
      (write-region "<h1>Trees</h1><p id=\"fruit\">Orchard</p>" nil
                    (expand-file-name "garden/tree.html" dir) nil 'quiet)
      (save-window-excursion
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (insert "Unrelated draft")
          (cl-letf (((symbol-function 'devdocs--relevant-docs) (lambda (_) (list doc)))
                    ((symbol-function 'devdocs--read-entry) (lambda (&rest _) entry)))
            (unwind-protect
                (progn
                  (let* ((display-buffer-overriding-action
                          '(display-buffer-no-window (allow-no-window . t)))
                         (out (emacsvox-test--command-output #'devdocs-lookup)))
                    (should-not (nth 1 out)))
                  (dolist (select '(nil t t))
                    (let* ((devdocs-window-select select)
                           (out (emacsvox-test--command-output #'devdocs-lookup)))
                      (should (eq select (eq (current-buffer) (get-buffer "*devdocs*"))))
                      (let ((wire (car out)))
                        (should (string-search "Orchard" wire))
                        (should-not (string-search "Orchard" wire
                                                   (1+ (string-search "Orchard" wire)))))
                      (should-not (string-search "Unrelated" (car out))))))
              (when-let* ((buf (get-buffer "*devdocs*"))) (kill-buffer buf)))))))))

(ert-deftest emacsvox-devdocs-search-leaves-feedback-to-the-browser ()
  "An external handoff cannot report an open page under point."
  (let (url)
    (with-temp-buffer
      (insert "Unrelated draft")
      (cl-letf (((symbol-function 'read-from-minibuffer) (lambda (&rest _) "Pear"))
                ((symbol-function 'browse-url) (lambda (target &rest _) (setq url target))))
        (should-not (nth 1 (emacsvox-test--command-output #'devdocs-search)))
        (should (string-suffix-p "Pear" url))))))

(provide 'emacsvox-devdocs-tests)
;;; emacsvox-devdocs-tests.el ends here

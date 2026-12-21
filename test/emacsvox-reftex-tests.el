;;; emacsvox-reftex-tests.el --- RefTeX advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated RefTeX advice.

;;; Code:

(require 'ert)
(require 'reftex)
(require 'reftex-index)
(require 'reftex-sel)
(require 'reftex-toc)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-reftex.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(defconst emacsvox-test--reftex-after-targets
  '(reftex-select-previous-heading
    reftex-select-next-heading
    reftex-toc-quit
    reftex-select-previous
    reftex-select-next
    reftex-select-accept
    reftex-toc-toggle-follow
    reftex-toc-toggle-labels
    reftex-toc-toggle-file-boundary
    reftex-toc-toggle-context
    reftex-index-next
    reftex-index-previous
    reftex-index-goto-entry
    reftex-index-goto-entry-and-hide
    reftex-index-view-entry
    reftex-index-toggle-follow
    reftex-index-toggle-context
    reftex-display-index
    reftex-index-quit
    reftex-index-quit-and-kill)
  "Current Emacs 31 RefTeX targets using direct after advice.")

(ert-deftest emacsvox-reftex-advice-is-directly-registered ()
  "RefTeX advice is attached directly to current Emacs 31 targets."
  (dolist (target emacsvox-test--reftex-after-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-reftex-obsolete-index-toggles-remain-absent ()
  "Loading RefTeX support does not recreate removed index toggles."
  (dolist
      (target
       '(reftex-index-toggle-labels
         reftex-index-toggle-file-boundary))
    (should-not (fboundp target))
    (should-not
     (fboundp
      (intern (format "emacsvox--advice-%s-after" target))))))

(ert-deftest emacsvox-reftex-selection-feedback-is-target-aware ()
  "Only the matching RefTeX selection command produces feedback."
  (let ((ems--interactive-fn-name 'reftex-select-next-heading)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-speak-line)
               (lambda (&rest _) (push 'line events))))
      (emacsvox--advice-reftex-select-previous-heading-after)
      (emacsvox--advice-reftex-select-next-heading-after))
    (should
     (equal
      (nreverse events)
      '(line (icon section))))))

(ert-deftest emacsvox-reftex-toggle-feedback-is-target-aware ()
  "RefTeX TOC toggles report the resulting state."
  (let ((ems--interactive-fn-name 'reftex-toc-toggle-labels)
        (reftex-toc-include-labels t)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'message)
               (lambda (format-string &rest arguments)
                 (push
                  (list 'message (apply #'format format-string arguments))
                  events))))
      (emacsvox--advice-reftex-toc-toggle-context-after)
      (emacsvox--advice-reftex-toc-toggle-labels-after))
    (should
     (equal
      (nreverse events)
      '((icon on) (message "Turned on labels. "))))))

(ert-deftest emacsvox-reftex-highlight-follows-the-overlay ()
  "Highlight the right buffer briefly without replacing explicit voices."
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (let* ((source (current-buffer))
           (highlight (make-overlay 1 1))
           (reftex-highlight-overlays (vector highlight))
           (voice-lock-mode t))
      (overlay-put highlight 'face 'highlight)
      (insert "Orchard " (propertize "Red" 'personality 'voice-animate)
              " " (propertize "Pear" 'personality 'inaudible))
      (set-buffer-modified-p nil)
      (with-temp-buffer
        (let ((out (emacsvox-test--command-output
                    (lambda () (interactive)
                      (reftex-highlight 0 1 17 source)))))
          (should-not (cadr out))))
      (should (eq 'voice-bolden (get-text-property 1 'personality)))
      (should (eq 'voice-animate (get-text-property 9 'personality)))
      (should (eq 'inaudible (get-text-property 13 'personality)))
      (reftex-highlight 0 2 4)
      (should-not (get-text-property 1 'personality))
      (should (eq 'voice-bolden (get-text-property 2 'personality)))
      (reftex-unhighlight 0)
      (should-not (get-text-property 2 'personality))
      (should (eq 'voice-animate (get-text-property 9 'personality)))
      (should (eq 'inaudible (get-text-property 13 'personality)))
      (should-not (buffer-modified-p)))))

(defun emacsvox-test--reftex-contents (document prepare check)
  "Open a real RefTeX contents list for DOCUMENT.
Run PREPARE in the LaTeX source and CHECK in the list with the source buffer."
  (unless (and (display-graphic-p) (not (get-buffer "*toc*")))
    (ert-skip "Requires a graphical frame and an unused RefTeX contents buffer"))
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (let* ((file (make-temp-file "test-guide" nil ".tex" document))
           (reftex-save-parse-info nil)
           (reftex-toc-follow-mode nil)
           (reftex-toc-include-file-boundaries nil)
           (reftex-toc-include-index-entries nil)
           (reftex-toc-include-labels nil)
           (reftex-last-toc-master nil)
           (source (find-file-noselect file)))
      (unwind-protect
          (progn
            (switch-to-buffer source)
            (latex-mode)
            (reftex-mode 1)
            (setq-local voice-lock-mode t)
            (with-silent-modifications (funcall prepare))
            (goto-char (point-min))
            (search-forward "Orchard")
            (emacsvox-test--command-output 'reftex-toc)
            (should (derived-mode-p 'reftex-toc-mode))
            (setq-local voice-lock-mode t)
            (funcall check source))
        (when (get-buffer "*toc*") (kill-buffer "*toc*"))
        (when (buffer-live-p source) (kill-buffer source))
        (delete-file file)))))

(ert-deftest emacsvox-reftex-graphical-contents-keep-each-title-distinct ()
  "Match both titles to their own source with RefTeX's space and label handling."
  (let ((reftex-highlight-selection nil))
    (emacsvox-test--reftex-contents
     (concat "\\documentclass{article}\n\\begin{document}\n\\section{Orchard}\n"
             "\\section{More Berry Jam}\nApples\n"
             "\\section{More  Berry\\label{fruit}\nJam}\nPears\n\\end{document}\n")
     (lambda ()
       (goto-char 1)
       (search-forward "Berry")
       (overlay-put (make-overlay (- (point) 5) (point)) 'invisible t)
       (search-forward "More")
       (put-text-property (- (point) 4) (point) 'personality 'voice-animate)
       (search-forward "Berry")
       (overlay-put (make-overlay (- (point) 5) (point)) 'secret t)
       (search-forward "Jam")
       (put-text-property (- (point) 3) (point) 'personality 'inaudible))
     (lambda (source)
       (goto-char 1)
       (search-forward "More Berry Jam")
       (should (string-search "Berry" (car (emacsvox-test--command-output 'emacsvox-speak-line))))
       (search-forward "More Berry Jam")
       (backward-char)
       (let* ((link (get-text-property (point) :data))
              (out (emacsvox-test--command-output 'emacsvox-speak-line))
              (wire (car out)))
         (should (eq source (marker-buffer (nth 4 link))))
         (should (eq 'voice-animate (get-text-property (- (point) 13) 'personality)))
         (should (string-search "More" wire))
         (should-not (string-search "Jam" wire))
         (emacsvox-test--check-live-only out "Berry"))))))

(ert-deftest emacsvox-reftex-graphical-contents-visit-source ()
  "Preview, visit and hide all read the actual source, preserving focus."
  (let ((reftex-highlight-selection 'both))
    (dolist (key '("SPC" "TAB" "RET"))
      (emacsvox-test--reftex-contents
       (concat "\\documentclass{article}\n\\begin{document}\n\\section{Orchard}\n"
               "\\section{More Berry Jam}\nPears\n\\end{document}\n")
       (lambda ()
         (goto-char 1)
         (search-forward "Berry")
         (put-text-property (- (point) 5) (point) 'secret t)
         (search-forward "Jam")
         (put-text-property (- (point) 3) (point) 'personality 'inaudible))
       (lambda (source)
         (let ((contents (selected-window)))
           (emacsvox-test--command-output 'reftex-toc-next)
           (reftex-toc-post-command-hook)
           (let* ((out (emacsvox-test--command-output (key-binding (kbd key))))
                  (wire (car out)))
             (should (= 2 (length (split-string wire "/large-movement\\."))))
             (should (= 2 (length (split-string wire "section"))))
             (should-not (string-match-p "TABLE-OF-CONTENTS\\|Jam\\|Orchard" wire))
             (emacsvox-test--check-live-only out "Berry"))
           (should (get-buffer-window source))
           (should (eq (selected-window)
                       (if (equal key "SPC") contents (get-buffer-window source))))
           (should (eq (window-live-p contents) (not (equal key "RET"))))))))))

(ert-deftest emacsvox-reftex-graphical-contents-steps ()
  "A character within the last entry is not a new item."
  (let ((emacsvox-speak-messages nil))
    (emacsvox-test--reftex-contents
     (concat "\\documentclass{article}\n\\begin{document}\n\\section{Orchard}\n"
             "\\section{Market}\nPears\n\\end{document}\n")
     #'ignore
     (lambda (_source)
       (dolist (step '(("p" "First entry") ("n" "Market" t) ("n" "Last entry")
                       ("n" "Last entry") ("p" "Market") ("p" "Orchard" t)
                       ("p" "First entry")))
         (let* ((out (emacsvox-test--command-output
                      (lambda () (interactive) (execute-kbd-macro (kbd (car step))))))
                (wire (car out)))
           (should (= 1 (length (cadr out))))
           (should (string-search (cadr step) wire))
           (should (= (if (nth 2 step) 2 1) (length (split-string wire "/item\\."))))))))))

(provide 'emacsvox-reftex-tests)
;;; emacsvox-reftex-tests.el ends here

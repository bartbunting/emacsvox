;;; emacsvox-helpful-tests.el --- Helpful advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'emacsvox-test-speech)
(require 'package)
(package-initialize)
(require 'helpful)
(load (expand-file-name "../lisp/integrations/emacsvox-helpful.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-helpful-advice-is-current-and-direct ()
  "Current Helpful targets use native advice directly."
  (dolist (target (cons 'helpful-visit-reference emacsvox-helpful--help-targets))
    (should (commandp target))
    (should (advice-member-p 'emacsvox target)))
  (dolist (entry emacsvox-helpful--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-helpful-side-window-keeps-point ()
  "Read the displayed page without moving an older buffer or selecting a window."
  (let ((old (generate-new-buffer "*helpful old page*"))
        (helpful-max-buffers nil) page)
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (switch-to-buffer old)
          (insert "Stale\nSaved position")
          (goto-char 8)
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (emacs-lisp-mode)
            (insert "fill-column")
            (goto-char 1)
            (let* ((existing (get-buffer "*helpful variable: fill-column*"))
                   (helpful-switch-buffer-function
                    (lambda (buffer)
                      (unless existing (setq page buffer))
                      (display-buffer buffer)))
                   (source (current-buffer))
                   (wire (car (emacsvox-test--command-output 'helpful-at-point))))
              (should (eq (current-buffer) source))
              (should (= 8 (with-current-buffer old (point))))
              (should-not (string-search "Stale" wire))
              (should (< (string-search "/help." wire) (string-search "fill-column" wire)))
              (should-not (string-match "^s$" wire (string-search "/help." wire))))))
      (when (buffer-live-p page) (kill-buffer page))
      (when (buffer-live-p old) (kill-buffer old)))))

(ert-deftest emacsvox-helpful-values-retain-speech-protection ()
  "Protect current, original and saved values and preserve explicit mutes."
  (with-temp-buffer
    (let* ((helpful--sym (make-symbol "orchard"))
           (value (concat "Apple " (propertize "Pears" 'secret t)
                          " " (propertize "Mute" 'personality 'inaudible))))
      (setq-local voice-lock-mode t)
      (dolist (helpful--view-literal '(t nil))
        (erase-buffer)
        (insert (helpful--format-value helpful--sym value))
        (goto-char 1)
        (let ((out (emacsvox-test--command-output 'emacsvox-speak-line)))
          (emacsvox-test--check-live-only out "Pears")
          (should (string-search "Apple" (nth 2 out)))
          (should-not (string-search "Mute" (car out))))
        (let ((field (propertize "Papaya" 'emacsvox-aural--password-source 'concealed)))
          (dolist (input (list field (list field)))
            (should-not (string-search "Papaya" (helpful--format-value helpful--sym input))))))
      (let ((helpful--view-literal t))
        (put helpful--sym 'emacsvox-sensitive t)
        (put helpful--sym 'saved-value '("Plum"))
        (put helpful--sym 'standard-value '("Plum"))
        (put helpful--sym 'sample (propertize "Plum" 'secret t))
        (dolist (text (list (helpful--format-value helpful--sym "Plum")
                            (helpful--format-properties helpful--sym)))
          (should (string-search "Plum" (emacsvox-aural--feedback-copy text t)))
          (should-not (string-search "Plum" (emacsvox-aural--feedback-copy text))))))))

(ert-deftest emacsvox-helpful-local-value-buffer-label ()
  "Retain the visible name and its protection on a working buffer button."
  (skip-unless (display-graphic-p))
  (with-temp-buffer
    (rename-buffer "Orchard Pears" t)
    (setq-local header-line-format (list (propertize "Pears" 'secret t)))
    (let ((source (current-buffer)))
      (with-temp-buffer
        (insert (helpful--button (format "#<buffer %s>" (buffer-name source))
                                 'helpful-buffer-button 'buffer source))
        (goto-char 1)
        (should (eq source (button-get (button-at (point)) 'buffer)))
        (let ((out (emacsvox-test--command-output 'emacsvox-speak-line)))
          (emacsvox-test--check-live-only out "Pears")
          (should (string-search "Orchard" (nth 2 out))))))))

(ert-deftest emacsvox-helpful-reference-reads-the-source ()
  "Read the actual referenced line, leaving non-reference text quiet."
  (let* ((path (make-temp-file "helpful-" nil ".el" ";; Fruit\n(defun apples () \"Pears\" nil)\n"))
         (source (find-file-noselect path)))
    (unwind-protect
        (save-window-excursion
          (with-current-buffer source
            (goto-char 1)
            (search-forward "Pears")
            (overlay-put (make-overlay (- (point) 5) (point)) 'secret t)
            (goto-char 1))
          (with-temp-buffer
            (switch-to-buffer (current-buffer))
            (insert "Name\n" (propertize "Source" 'helpful-pos 10 'helpful-path path))
            (helpful-mode)
            (setq-local helpful--sym 'apples)
            (goto-char 1)
            (should-not (cadr (emacsvox-test--command-output 'helpful-visit-reference)))
            (forward-line)
            (let ((out (emacsvox-test--command-output 'helpful-visit-reference)))
              (should (eq source (current-buffer)))
              (should (= 2 (line-number-at-pos)))
              (should (< (string-search "/large-movement." (car out))
                         (string-search "apples" (car out))))
              (emacsvox-test--check-live-only out "Pears"))))
      (when (buffer-live-p source) (kill-buffer source))
      (delete-file path))))

(ert-deftest emacsvox-helpful-close-cue-needs-a-closed-buffer ()
  "An empty or refused close leaves the success cue quiet."
  (let ((page (generate-new-buffer "*helpful fruit*")))
    (unwind-protect
        (progn
          (with-current-buffer page (helpful-mode))
          (cl-letf (((symbol-function 'buffer-list)
                     (lambda (&optional _) (when (buffer-live-p page) (list page)))))
            (let ((kill-buffer-query-functions (list (lambda () nil))))
              (should-not (cadr (emacsvox-test--command-output 'helpful-kill-buffers)))
              (should (buffer-live-p page)))
            (let ((out (emacsvox-test--command-output 'helpful-kill-buffers nil 2)))
              (should-not (buffer-live-p page))
              (should (= 1 (length (cadr out))))
              (should (< (string-search "/close-object." (car out))
                         (string-search "Help buffers closed" (car out)))))))
      (when (buffer-live-p page) (kill-buffer page)))))

(provide 'emacsvox-helpful-tests)
;;; emacsvox-helpful-tests.el ends here

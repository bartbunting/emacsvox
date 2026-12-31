;;; emacsvox-view-tests.el --- View advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated View advice.

;;; Code:

(require 'cl-lib)
(require 'ert)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-view.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(ert-deftest emacsvox-view-advice-is-directly-registered ()
  "Check View entry, exit and navigation on supported commands."
  (dolist (target '(view-mode View-exit View-leave View-exit-and-edit
                    View-kill-and-leave View-quit-all View-quit
                    view-buffer view-buffer-other-frame view-buffer-other-window
                    view-emacs-FAQ view-emacs-debugging view-emacs-problems view-emacs-todo
                    view-external-packages view-file view-file-other-frame view-file-other-window
                    view-hello-file view-lossage View-search-regexp-forward View-search-regexp-backward
                    View-search-last-regexp-backward View-search-last-regexp-forward
                    View-scroll-half-page-backward View-scroll-half-page-forward
                    View-scroll-line-backward View-scroll-line-forward
                    View-scroll-page-backward View-scroll-page-forward
                    View-scroll-page-backward-set-page-size View-scroll-page-forward-set-page-size
                    View-revert-buffer-scroll-page-forward View-back-to-mark View-goto-line
                    View-scroll-to-buffer-end View-goto-percent))
    (ert-info ((symbol-name target))
      (should (commandp target))
      (should (advice-member-p 'emacsvox target)))))

(ert-deftest emacsvox-view-line-to-top-restores-spoken-recenter-command ()
  "Moving the current line to the window top speaks and cues the result."
  (let (events)
    (cl-letf (((symbol-function 'recenter)
               (lambda (position) (push (list 'recenter position) events)))
              ((symbol-function 'emacsvox-speak-line)
               (lambda () (push 'speak-line events)))
              ((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events))))
      (call-interactively #'emacsvox-view-line-to-top))
    (should
     (equal
      (nreverse events)
      '((recenter 0) speak-line (icon select-object))))))

(ert-deftest emacsvox-view-keys-and-outline-respect-the-source ()
  "A View visit preserves local bindings and independently enabled Outline."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((map (make-sparse-keymap)))
        (use-local-map map)
        (define-key map emacsvox-prefix #'end-of-line)
        (view-mode 1)
        (should (eq (lookup-key map emacsvox-prefix) 'end-of-line))
        (should (keymapp (key-binding emacsvox-prefix)))
        (should outline-minor-mode)
        (dolist (key '("," "M-d" "M-n" "M-p" "SPC" "[" "]" "c" "d"))
          (ert-info (key) (should (commandp (key-binding (kbd key))))))
        (should (eq (key-binding (kbd "C-j")) 'emacsvox-hide-speak-block-sans-prefix))
        (should (eq (key-binding (kbd "SPC")) 'View-scroll-page-forward))
        (view-mode -1)
        (should-not outline-minor-mode)
        (should (eq (key-binding emacsvox-prefix) 'end-of-line))
        (outline-minor-mode 1)
        (view-mode 1)
        (view-mode -1)
        (should outline-minor-mode)
        (outline-minor-mode -1)
        (view-mode 1)
        (outline-minor-mode -1)
        (outline-minor-mode 1)
        (view-mode -1)
        (should outline-minor-mode)))))

(ert-deftest emacsvox-view-mode-and-quit-report-only-changes ()
  "Report one real entry or exit and respect a request to keep viewing."
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let ((emacsvox-speak-messages t) (inhibit-message nil))
        (let* ((wire (car (emacsvox-test--command-output #'view-mode 1)))
               (cue (string-search "/open-object." wire)))
          (should cue)
          (when (display-graphic-p)
            (should (string-search "Entered view mode" wire cue))
            (should-not (string-search "enabled in current buffer" wire))))
        (should-not (cadr (emacsvox-test--command-output #'view-mode 1)))
        (let ((emacsvox-speak-messages nil))
          (should (string-search "/close-object."
                                 (car (emacsvox-test--command-output #'View-exit))))
          (should-not view-mode)
          (should-not (cadr (emacsvox-test--command-output #'View-exit))))
        (view-mode 1)
        (let ((wire (car (emacsvox-test--command-output #'view-mode -1))))
          (should (string-search "/close-object." wire))
          (should-not (string-search "/open-object." wire)))))))

(ert-deftest emacsvox-view-jumps-and-searches-follow-point ()
  "Use the actual line number, keep privacy marks and do not repeat a missed search."
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "First\nPick Pears\nSort\nPick Apples\nFinish\n")
      (overlay-put (make-overlay 12 17) 'secret t)
      (goto-char (point-min))
      (let ((emacsvox-speak-messages nil) (view-last-regexp "Pick")
            (view-overlay nil))
        (let ((out (emacsvox-test--command-output #'View-goto-line 2)))
          (should (string-search "line 2" (car out)))
          (emacsvox-test--check-live-only out "Pears"))
        (let ((wire (car (emacsvox-test--command-output #'View-goto-line 700))))
          (should (string-search "line 6" wire))
          (should-not (string-search "700" wire)))
        (let ((wire (car (emacsvox-test--command-output #'View-back-to-mark))))
          (should (string-search "/large-movement." wire))
          (should (= (line-number-at-pos) 2)))
        (let ((wire (car (emacsvox-test--command-output #'View-search-last-regexp-forward))))
          (should (string-search "/search-hit." wire))
          (should (string-search "Apples" wire)))
        (let ((wait (symbol-function 'sit-for)))
          (cl-letf (((symbol-function 'sit-for)
                     (lambda (seconds &rest args)
                       (unless (equal seconds 4) (apply wait seconds args)))))
            (should-not (cadr (emacsvox-test--command-output #'View-search-last-regexp-forward)))))
        (let ((out (emacsvox-test--command-output #'View-search-last-regexp-backward)))
          (should (string-search "/search-hit." (car out)))
          (emacsvox-test--check-live-only out "Pears"))))))

(ert-deftest emacsvox-view-pages-follow-the-window-without-resizing ()
  "Read one actual page, including wrapped rows, and preserve the other window."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (dotimes (i 60)
        (insert (format "Row%02d " i)
                (if (= i 8) (make-string (* 2 (frame-width)) ?x) "baskets") "\n"))
      (goto-char (point-min))
      (view-mode 1)
      (let* ((window (selected-window)) (other (split-window-below 13))
             (height (window-height window)) (other-point (window-point other))
             (view-scroll-auto-exit nil) (emacsvox-speak-messages nil)
             (scroll-preserve-screen-position nil))
        (redisplay t)
        (dolist (cmd '(View-scroll-page-forward View-scroll-line-forward View-scroll-line-backward
                       View-scroll-half-page-forward View-scroll-half-page-backward
                       View-revert-buffer-scroll-page-forward View-scroll-page-backward
                       View-goto-percent View-scroll-to-buffer-end))
          (ert-info ((symbol-name cmd))
            (let* ((wire (car (emacsvox-test--command-output
                               cmd (and (eq cmd 'View-goto-percent) 65))))
                   (icon (if (eq cmd 'View-scroll-to-buffer-end) "/large-movement." "/scroll."))
                   (stop (string-search "s\n" wire))
                   (cue (string-search icon wire)))
              (redisplay t)
              (should (eq window (selected-window)))
              (should (= height (window-height)))
              (should (window-live-p other))
              (should (= other-point (window-point other)))
              (should (and stop cue (< stop cue)))
              (should-not (string-search icon wire (1+ cue)))
              (let ((page (buffer-substring-no-properties (window-start) (window-end nil t))))
                (should (string-search "Row" page))
                (dotimes (i 60)
                  (let ((label (format "Row%02d" i)))
                    (ert-info (label)
                      (should (eq (not (string-search label wire))
                                  (not (string-search label page)))))))))))))))

(ert-deftest emacsvox-view-end-keeps-the-quit-hint-and-restores-the-source ()
  "Auto-exit returns to the source without calling it a page of the manual."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (delete-other-windows)
    (let ((source (generate-new-buffer "Notes"))
          (page (generate-new-buffer "Orchard"))
          (view-scroll-auto-exit nil) (view-inhibit-help-message t)
          (emacsvox-speak-messages t) (inhibit-message nil))
      (unwind-protect
          (progn
            (switch-to-buffer source)
            (insert "Unrelated source contents")
            (with-current-buffer page
              (dotimes (i 70) (insert (format "Row%02d Harvest\n" i))))
            (let* ((wire (car (emacsvox-test--command-output
                               (lambda () (interactive)
                                 (funcall-interactively #'view-buffer-other-window page)))))
                   (stop (string-search "s\n" wire)) (cue (string-search "/open-object." wire)))
              (should (and stop cue (< stop cue)))
              (should (string-search "Orchard" wire cue)))
            (goto-char (point-min))
            (redisplay t)
            (let ((wire (car (emacsvox-test--command-output
                              (lambda () (interactive) (execute-kbd-macro (kbd "SPC")))))))
              (should (string-search "/scroll." wire))
              (should (get-buffer-window source)))
            (goto-char (point-max))
            (recenter -1)
            (redisplay t)
            (let ((wire (cl-letf (((symbol-function 'ding) #'ignore))
                          (car (emacsvox-test--command-output #'View-scroll-page-forward)))))
              (should (string-search "End of buffer" wire))
              (should-not (string-search "/scroll." wire)))
            (let* ((view-scroll-auto-exit t)
                   (wire (car (emacsvox-test--command-output #'View-scroll-page-forward))))
              (should (eq source (window-buffer)))
              (should (string-search "/close-object." wire))
              (should (string-search "Notes" wire))
              (should-not (string-search "Unrelated" wire))
              (should-not (string-search "/scroll." wire))))
        (dolist (buffer (list source page))
          (when (buffer-live-p buffer) (kill-buffer buffer)))))))

(ert-deftest emacsvox-view-lossage-identifies-help-without-taking-focus ()
  "View Lossage can leave the selected window in the source."
  (require 'emacsvox-test-speech)
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (rename-buffer "Garden viewer" t)
      (let ((old (get-buffer "*Help*")) (source (current-buffer))
            (help-window-select nil) (view-lossage-auto-refresh nil)
            (emacsvox-speak-messages nil))
        (when old (with-current-buffer old (rename-buffer " *old help*" t)))
        (unwind-protect
            (cl-letf (((symbol-function 'recent-keys) (lambda (&rest _) [?x])))
              (let ((wire (car (emacsvox-test--command-output #'view-lossage))))
                (should (get-buffer-window "*Help*"))
                (should (eq source (window-buffer)))
                (should (string-search "Help" wire))
                (should-not (string-search "Garden viewer" wire))))
          (when (get-buffer "*Help*") (kill-buffer "*Help*"))
          (when old (with-current-buffer old (rename-buffer "*Help*"))))))))

(provide 'emacsvox-view-tests)
;;; emacsvox-view-tests.el ends here

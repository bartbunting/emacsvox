;;; emacsvox-exwm-tests.el --- EXWM advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'emacsvox-test-speech)
(require 'package)
(package-initialize)
(mapc #'require '(exwm exwm-floating exwm-input exwm-layout exwm-workspace))
(load (expand-file-name "../lisp/integrations/emacsvox-exwm.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-exwm-advice-is-current-and-direct ()
  "Install native feedback on the EXWM commands."
  (dolist (target (append emacsvox-exwm--window-commands emacsvox-exwm--workspace-commands))
    (should (commandp target))
    (should (advice-member-p 'emacsvox target))))

(ert-deftest emacsvox-exwm-no-client-is-not-a-change ()
  "Do not claim a floating, input or fullscreen change without an X client."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (dolist (target '(exwm-floating-hide exwm-floating-toggle-floating
                        exwm-input-grab-keyboard exwm-input-release-keyboard
                        exwm-input-toggle-keyboard exwm-layout-set-fullscreen
                        exwm-layout-unset-fullscreen))
        (should-not (cadr (emacsvox-test--command-output target)))))))

(ert-deftest emacsvox-exwm-mode-line-follows-the-window ()
  "Respect a window-specific mode line and repeat only a real change."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (setq-local mode-line-format "Fruit")
      (let ((window (split-window-below)))
        (select-window window)
        (set-window-parameter window 'mode-line-format '("Fruit"))
        (dolist (case '((-1 "off") (1 "on")))
          (let* ((out (emacsvox-test--command-output 'exwm-layout-toggle-mode-line (car case) 2))
                 (wire (car out)) (status (cadr case)))
            (should (equal mode-line-format "Fruit"))
            (should (eq (eq (window-parameter window 'mode-line-format) 'none)
                        (< (car case) 0)))
            (should (= 1 (length (cadr out))))
            (should (< (string-search (format "/%s." status) wire)
                       (string-search (format "Turned %s mode line" status) wire)))))
        (dolist (cmd '(exwm-layout-hide-mode-line exwm-layout-show-mode-line))
          (let ((out (emacsvox-test--command-output cmd nil 2)))
            (should (= 1 (length (cadr out))))
            (should (string-search (if (eq cmd 'exwm-layout-hide-mode-line)
                                       "/close-object." "/open-object.")
                                   (car out)))))))))

(ert-deftest emacsvox-exwm-single-workspace ()
  "Cycling or switching to the sole workspace leaves the title quiet."
  (let* ((exwm-workspace--current (selected-frame))
         (exwm-workspace--list (list exwm-workspace--current)))
    (should-not (cadr (emacsvox-test--command-output 'emacsvox-exwm-workspace-cycle)))
    (should-not (cadr (emacsvox-test--command-output 'exwm-workspace-switch 0)))
    (when (display-graphic-p)
      (let* ((exwm--id-buffer-alist nil)
             (exwm-workspace--switch-history nil)
             (exwm-workspace--switch-history-outdated t)
             (unread-command-events '(?\C-j 7))
             (emacsvox-speak-messages t)
             (wire (car (emacsvox-test--command-output 'exwm-workspace-switch)))
             (prompt (string-search "Switch to" wire)))
        (should prompt)
        (should-not (string-search "Switch to" wire (1+ prompt)))
        (should-not (string-search "/select-object." wire))))))

(ert-deftest emacsvox-exwm-prefix-recovery-preserves-speech-commands ()
  "EXWM offers simulation-key recovery without consuming another command."
  (dolist (prefix '("C-e" "C-c e" "<f12> <f11>"))
    (let ((emacsvox-prefix (kbd prefix))
          (emacsvox-keymap (copy-keymap emacsvox-keymap))
          (exwm-mode-map (make-sparse-keymap)))
      (cl-letf (((symbol-function 'emacsvox-keymap) emacsvox-keymap)
                ((symbol-function 'emacsvox-speak-frame-title) #'ignore))
        (dotimes (_ 2) (emacsvox-exwm-mode-hook))
        (should (eq (lookup-key exwm-mode-map (vconcat emacsvox-prefix "e"))
                    'exwm-input-send-simulation-key))
        (should (eq (lookup-key emacsvox-keymap (kbd "C-c"))
                    'emacsvox-selective-display))
        (unless (equal prefix "C-c e")
          (should (eq (lookup-key exwm-mode-map
                                     (vconcat emacsvox-prefix emacsvox-prefix))
                      'exwm-input-send-simulation-key)))))))

(ert-deftest emacsvox-exwm-switch-create-uses-the-actual-destination ()
  "Read the mapped label only when the internal switch reaches that workspace."
  (let ((exwm-workspace--current nil)
        (exwm-workspace--list (list (selected-frame)))
        (exwm-workspace-index-map (lambda (_) (propertize "Pears" 'secret t))))
    (cl-letf (((symbol-function 'exwm-workspace-switch)
               (lambda (index &optional _force)
                 (setq exwm-workspace--current (nth index exwm-workspace--list)))))
      (let ((out (emacsvox-test--command-output 'exwm-workspace-switch-create 0 2)))
        (should (= 1 (length (cadr out))))
        (should (< (string-search "/select-object." (car out))
                   (string-search "Pears" (car out))))
        (emacsvox-test--check-live-only out "Pears")))))

(provide 'emacsvox-exwm-tests)
;;; emacsvox-exwm-tests.el ends here

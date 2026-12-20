;;; emacsvox-tar-tests.el --- Tar mode advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated Tar mode advice.

;;; Code:

(require 'ert)
(require 'tar-mode)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-tar.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(ert-deftest emacsvox-tar-inspection-keys-work-on-load ()
  "Check the inspection keys in a listing when the integration loads."
  (let ((tar-mode-map (copy-keymap tar-mode-map))
        (module (symbol-file 'emacsvox-tar-speak-file-size)))
    (with-temp-buffer
      (use-local-map tar-mode-map)
      (dolist (key '("z" "/" "c"))
        (define-key tar-mode-map key nil))
      (load module nil t t)
      (should (eq (key-binding "z") #'emacsvox-tar-speak-file-size))
      (should (eq (key-binding "/") #'emacsvox-tar-speak-file-permissions))
      (should (eq (key-binding "c") #'emacsvox-tar-speak-file-date)))))

(defconst emacsvox-test--tar-after-targets
  '(tar-next-line
    tar-previous-line
    tar-flag-deleted
    tar-unflag
    tar-unflag-backwards
    tar-extract
    tar-extract-other-window
    tar-view)
  "Current Emacs 31 Tar mode targets using direct after advice.")

(ert-deftest emacsvox-tar-advice-is-directly-registered ()
  "Tar mode advice is attached directly to current Emacs 31 targets."
  (dolist (target emacsvox-test--tar-after-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target))))
  (should-not (fboundp 'tar-quit)))

(ert-deftest emacsvox-tar-navigation-feedback-is-target-aware ()
  "Only the matching Tar navigation command speaks."
  (let ((ems--interactive-fn-name 'tar-previous-line)
        events)
    (cl-letf (((symbol-function 'emacsvox-tar-speak-line)
               (lambda () (push 'line events))))
      (emacsvox--advice-tar-next-line-after)
      (emacsvox--advice-tar-previous-line-after))
    (should (equal events '(line)))))

(ert-deftest emacsvox-tar-marking-feedback-is-target-aware ()
  "Tar marking commands retain their distinct auditory icons."
  (let ((ems--interactive-fn-name 'tar-unflag-backwards)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-tar-speak-line)
               (lambda () (push 'line events))))
      (emacsvox--advice-tar-flag-deleted-after)
      (emacsvox--advice-tar-unflag-after)
      (emacsvox--advice-tar-unflag-backwards-after))
    (should
     (equal
      (nreverse events)
      '((icon yank-object) line)))))

(ert-deftest emacsvox-tar-open-feedback-is-target-aware ()
  "Only the matching Tar open command cues and speaks."
  (let ((ems--interactive-fn-name 'tar-view)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-speak-mode-line)
               (lambda () (push 'mode-line events))))
      (emacsvox--advice-tar-extract-after)
      (emacsvox--advice-tar-extract-other-window-after)
      (emacsvox--advice-tar-view-after))
    (should
     (equal
      (nreverse events)
      '((icon open-object) mode-line)))))

(ert-deftest emacsvox-tar-permissions-keep-special-bits-in-their-slots ()
  "Announce setuid, setgid and sticky bits with and without execute bits."
  (let ((major-mode 'tar-mode))
    (dolist (case '((#o755 "rwxr-xr-x") (#o4755 "rwsr-xr-x")
                    (#o2755 "rwxr-sr-x") (#o1755 "rwxr-xr-t")
                    (#o7644 "rwSr-Sr-T")))
      (cl-letf (((symbol-function 'tar-current-descriptor)
                 (lambda ()
                   (make-tar-header 0 "sample" (car case) 0 0 0 0 0 nil nil
                                    nil nil nil 0 0))))
        (should (equal (emacsvox-tar-speak-file-permissions)
                       (concat "Permissions " (cadr case))))))))

(provide 'emacsvox-tar-tests)
;;; emacsvox-tar-tests.el ends here

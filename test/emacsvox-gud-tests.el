;;; emacsvox-gud-tests.el --- GUD advice tests -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'ert)
(require 'gud)
(require 'emacsvox-test-speech)
(load
 (expand-file-name "../lisp/integrations/emacsvox-gud.el"
                   (file-name-directory (or load-file-name buffer-file-name)))
 nil nil)

(ert-deftest emacsvox-gud-advice-is-directly-registered ()
  (should
   (advice-member-p
    #'emacsvox-gud--displayed-line
    'gud-display-line))
  (dolist (target emacsvox-gud--command-targets)
    (should
     (fboundp
      (intern (format "emacsvox--advice-%s-around" target))))
    (should-not (fboundp target))))

(ert-deftest emacsvox-gud-generated-command-registers-when-defined ()
  (let ((calls 0) events)
    (unwind-protect
        (progn
          (fset
           'gud-break
           (lambda (arg)
             (setq calls (1+ calls))
             (should (= arg 3))
             'result))
          (emacsvox-gud--install-command-advice)
          (should
           (advice-member-p
            #'emacsvox--advice-gud-break-around
            'gud-break))
          (cl-letf (((symbol-function 'emacsvox-icon)
                     (lambda (icon) (push icon events))))
            (should (eq 'result (gud-break 3))))
          (should (= calls 1))
          (should (equal events '(select-object))))
      (when (fboundp 'gud-break)
        (advice-remove 'gud-break #'emacsvox--advice-gud-break-around)
        (fmakunbound 'gud-break)))))

(ert-deftest emacsvox-gud-display-line-speaks-source-position ()
  "A missing file must not sound like another stop on the last line."
  (save-window-excursion
    (with-temp-buffer
      (insert "Orchard\nA " (propertize "Pear" 'secret t) " tree.\n")
      (let ((source (current-buffer))
            (gud-overlay-arrow-position nil)
            (gud-highlight-current-line nil))
        (with-temp-buffer
          (let* ((gud-comint-buffer (current-buffer))
                 (gud-find-file (lambda (path) (and (equal path "fruit.c") source)))
                 (show (lambda (path)
                         (emacsvox-test--command-output
                          (lambda ()
                            (interactive)
                            (gud-display-line path 2))))))
            (should-not (nth 1 (funcall show "missing.c")))
            (dotimes (_ 2)
              (let* ((out (funcall show "fruit.c"))
                     (wire (car out))
                     (cue (string-search "/large-movement." wire)))
                (emacsvox-test--check-live-only out "Pear")
                (should cue)
                (should (< cue (string-search "Pear" wire)))
                (should-not (string-match "^s$" wire cue))
                (should (= 1 (length (nth 1 out)))))
              (should (eq (marker-buffer gud-overlay-arrow-position) source))
              (should-not (nth 1 (funcall show "missing.c"))))))))))

(ert-deftest emacsvox-gud-requires-the-requested-source-line ()
  "A stale stop can leave GUD's marker at the end of a shortened file."
  (save-window-excursion
    (with-temp-buffer
      (insert "Orchard\nA " (propertize "Pear" 'secret t) " tree.\nLast Apple")
      (narrow-to-region 1 5)
      (let ((source (current-buffer))
            (gud-overlay-arrow-position nil)
            (gud-highlight-current-line nil))
        (with-temp-buffer
          (let* ((gud-comint-buffer (current-buffer))
                 (gud-find-file (lambda (_) source))
                 (show (lambda (line &optional column)
                         (emacsvox-test--command-output
                          (lambda ()
                            (interactive)
                            (should (eq (gud-display-line "fruit.c" line column)
                                        gud-overlay-arrow-position)))))))
            (emacsvox-test--check-live-only (funcall show 2 3) "Pear")
            (should (string-search "Last Apple" (car (funcall show 3))))
            (dolist (line '(4 12 0))
              (should-not (nth 1 (funcall show line))))
            (should-not (nth 1 (funcall show 1 10)))
            (emacsvox-test--check-live-only (funcall show 2) "Pear")))))))

(provide 'emacsvox-gud-tests)

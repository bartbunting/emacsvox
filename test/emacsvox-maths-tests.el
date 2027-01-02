;;; emacsvox-maths-tests.el --- Maths advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'cl-lib)
(require 'ert)
(require 'package)
(package-initialize)
(require 'preview)
(require 'emacsvox-test-speech)
(load (expand-file-name "../lisp/integrations/emacsvox-maths.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-maths-advice-is-current-and-direct ()
  "The current preview target uses native advice directly."
  (dolist (entry emacsvox-maths--advice)
    (pcase-let ((`(,target ,where ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-maths-preview-feedback-is-target-aware ()
  "Only interactive preview sends the expression to the Maths client."
  (with-temp-buffer
    (insert "x")
    (let ((overlay (make-overlay (point-min) (point-max)))
          (emacsvox-maths (make-emacsvox-maths :client-process 'fake))
          calls)
      (overlay-put overlay 'preview-state 'active)
      (goto-char (point-min))
      (cl-letf (((symbol-function 'process-live-p)
                 (lambda (process) (eq process 'fake)))
                ((symbol-function 'emacsvox-maths-guess-tex)
                 (lambda () "$x$"))
                ((symbol-function 'emacsvox-maths-enter)
                 (lambda (latex) (push latex calls))))
        (let ((ems--interactive-fn-name 'other-command))
          (emacsvox--advice-preview-at-point-after))
        (let ((ems--interactive-fn-name 'preview-at-point))
          (emacsvox--advice-preview-at-point-after)))
      (should (equal calls '("$x$"))))))

(defmacro emacsvox-maths-test--session (&rest body)
  "Handle replies in a disposable client and Spoken Math buffer."
  (declare (indent 0))
  `(save-window-excursion
     (let* ((client (generate-new-buffer " *maths test client*"))
            (output (generate-new-buffer " *maths test output*"))
            (process (make-pipe-process :buffer client :name "maths-test" :noquery t))
            (emacsvox-maths
             (make-emacsvox-maths :client-buffer client :client-process process
                                  :server-process process :output output))
            (emacsvox-speak-messages nil))
       (unwind-protect
           (progn (with-current-buffer output (emacsvox-maths-spoken-mode)) ,@body)
         (when (process-live-p process) (delete-process process))
         (kill-buffer output)
         (kill-buffer client)))))

(defun emacsvox-maths-test--receive (reply)
  "Collect the real feedback for one fragment of a Maths REPLY."
  (emacsvox-test--command-output
   (lambda ()
     (interactive)
     (emacsvox-maths-process-filter (emacsvox-maths-client-process emacsvox-maths) reply))))

(ert-deftest emacsvox-maths-keeps-a-navigation-label-and-value-together ()
  (emacsvox-maths-test--session
    (should-not (cadr (emacsvox-maths-test--receive "(exp (exp \"Numerator\")")))
    (should (zerop (buffer-size output)))
    (let ((out (emacsvox-maths-test--receive " (exp \"three x\"))")))
      (should (= 1 (length (cadr out))))
      (should (string-search "Numerator three x" (car out)))
      (should (zerop (buffer-size client))))
    (should-not (cadr (emacsvox-maths-test--receive "(exp )")))
    (let ((out (emacsvox-maths-test--receive
                "(exp (exp ) (exp (text ((average-pitch . 6)) \"two\") (pause . 250) \"cubed\"))")))
      (should (= 1 (length (cadr out))))
      (should (string-search "cubed" (car out))))
    (with-current-buffer output
      (should (equal "Numerator\nthree x\n\ftwo\ncubed\n\f" (buffer-string)))
      (should (looking-at-p "two"))
      (should (get-text-property (point) 'personality))
      (forward-line)
      (should (= 250 (get-text-property (point) 'pause))))))

(ert-deftest emacsvox-maths-describes-direction-boundaries ()
  (emacsvox-maths-test--session
    (pcase-dolist (`(,key ,name ,expected)
                   '(("38" "UP" "Top of tree")
                     ("39" "RIGHT" "Last node at this level")
                     ("40" "DOWN" "Bottom of tree")
                     ("37" "LEFT" "First node at this level")))
      (dolist (code (list key name))
        (let ((out (emacsvox-maths-test--receive (format "(error %S)" code))))
          (should (string-search expected (car out)))
          (should (= 1 (length (cadr out)))))))
    (should (zerop (buffer-size output)))))

(provide 'emacsvox-maths-tests)
;;; emacsvox-maths-tests.el ends here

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

(defun emacsvox-maths-test--exchange (command)
  "Return the feedback and requests from running COMMAND."
  (let (requests)
    (list
     (emacsvox-test--command-output
      (lambda ()
        (interactive)
        (let ((send (symbol-function 'process-send-string)))
          (cl-letf (((symbol-function 'process-send-string)
                     (lambda (proc text)
                       (if (eq proc (emacsvox-maths-client-process emacsvox-maths))
                           (push text requests)
                         (funcall send proc text)))))
            (funcall command)))))
     (nreverse requests))))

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

(ert-deftest emacsvox-maths-reads-complete-auctex-expressions-in-place ()
  (require 'latex)
  (let ((emacsvox-maths (make-emacsvox-maths)))
    (pcase-dolist
        (`(,source ,expected)
         '(("$x+31$ next" "x+31") ("$x+31$ next" "x+31")
           ("\\(x+31\\) next" "x+31") ("\\[x+31\\] next" "x+31")
           ("\\begin{equation}x+31\\end{equation} next" "x+31")
           ("\\begin{equation*}x+31\\end{equation*}" "x+31")
           ("$x+31\\$+7$" "x+31\\$+7") ("$x+31" nil) ("\\(x+31" nil)))
      (with-temp-buffer
        (LaTeX-mode)
        (insert source)
        (goto-char (point-min))
        (search-forward "x+")
        (overlay-put (make-overlay (point) (1+ (point))) 'secret t)
        (let* ((before (point))
               (answer (emacsvox-maths-guess-input)))
          (should (= before (point)))
          (should (equal answer expected))
          (when expected
            (should (emacsvox-aural--marked-string-p answer))))))))

(ert-deftest emacsvox-maths-reads-the-selected-calc-entry-without-copying ()
  (require 'calc)
  (require 'calc-yank)
  (let* ((kill-ring (list "Previous copy")) (kill-ring-yank-pointer kill-ring)
         (interprogram-cut-function (lambda (&rest _) (ert-fail "Unexpected clipboard write")))
         (interprogram-paste-function (lambda () (ert-fail "Unexpected clipboard read")))
         (calc-buffer-list nil) (calc-settings-file nil) (calc-display-trail nil)
         (calc-stack (list (list 'top-of-stack 1 nil))))
    (with-temp-buffer
      (calc-mode)
      (should-not (emacsvox-maths-guess-calc))
      (calc-push-list '(9148 7))
      (calc-renumber-stack)
      (calc-cursor-stack-index 2)
      (search-forward "91")
      (overlay-put (make-overlay (point) (1+ (point))) 'secret t)
      (let* ((before (point)) (answer (emacsvox-maths-guess-calc)))
        (should (equal answer "9148"))
        (should (emacsvox-aural--marked-string-p answer))
        (should (= before (point))))
      (goto-char (point-max))
      (should (equal "7" (emacsvox-maths-guess-calc)))
      (should (equal kill-ring '("Previous copy"))))))

(ert-deftest emacsvox-maths-keeps-fast-requests-and-their-privacy-in-order ()
  (emacsvox-maths-test--session
    (cl-flet ((answer (text)
                (emacsvox-maths-test--exchange
                 (lambda () (emacsvox-maths-process-filter process text)))))
      (let ((start (emacsvox-maths-test--exchange
                    (lambda ()
                      (emacsvox-maths-enter "13260157")
                      (emacsvox-maths-enter (propertize "74531286+4" 'secret t))
                      (emacsvox-maths-down)
                      (emacsvox-maths-enter "13260157")))))
        (should (equal '("enter: 13260157") (cadr start))))
      (should-not (cadr (answer "(welcome \"Maths\")\n")))
      (should-not (cadr (answer "(exp (exp ) (exp \"1326")))
      (let ((first (answer "0157\"))")))
        (should (string-search "13260157" (nth 2 (car first))))
        (should (equal '("enter: 74531286+4") (cadr first))))
      (let ((second (answer "(exp (exp ) (exp \"74531286 plus four\"))")))
        (emacsvox-test--check-live-only (car second) "74531286")
        (should (equal '("down:\n") (cadr second))))
      (let ((third (answer "(exp (exp ) (exp \"74531286\"))")))
        (emacsvox-test--check-live-only (car third) "74531286")
        (should (equal '("enter: 13260157") (cadr third))))
      (let ((last (answer "(exp \"13260157\")")))
        (should (string-search "13260157" (nth 2 (car last))))
        (should-not (cadr last)))
      (with-current-buffer output
        (goto-char (point-min))
        (should-not (emacsvox-aural--marked-at-p (point)))
        (search-forward "74531286")
        (should (emacsvox-aural--marked-at-p (1- (point))))
        (search-forward "13260157")
        (should-not (emacsvox-aural--marked-at-p (1- (point))))))))

(ert-deftest emacsvox-maths-protects-concealed-and-muted-results ()
  (emacsvox-maths-test--session
    (let ((voice-lock-mode t))
      (dolist (props '((emacsvox-aural--password-source concealed) (personality inaudible)))
        (emacsvox-maths-test--exchange
         (lambda () (emacsvox-maths-enter (apply #'propertize "2^3" props))))
        (let ((out (emacsvox-maths-test--receive
                    "(exp \"two\" (text ((average-pitch . 6)) \"cubed\"))")))
          (should-not (string-match-p "two\\|cubed" (car out)))
          (when (eq (car props) 'emacsvox-aural--password-source)
            (should-not (string-match-p "two\\|cubed" (nth 2 out)))))))))

(ert-deftest emacsvox-maths-explains-unavailable-commands-without-starting-a-process ()
  (let ((emacsvox-maths nil) (emacsvox-maths-inferior-program nil))
    (should (string-search "Node.js" (error-message-string
                                      (should-error (emacsvox-maths-restart) :type 'user-error))))
    (let ((emacsvox-maths-inferior-program (expand-file-name invocation-name invocation-directory))
          (emacsvox-maths-server-program (make-temp-name (expand-file-name "absent" temporary-file-directory))))
      (should (string-search "math-server.js" (error-message-string
                                               (should-error (emacsvox-maths-start) :type 'user-error)))))
    (should-not (emacsvox-maths-shutdown))
    (should-error (emacsvox-maths-flush-output) :type 'user-error)
    (dolist (move '(emacsvox-maths-up emacsvox-maths-left emacsvox-maths-down
                    emacsvox-maths-right emacsvox-maths-root emacsvox-maths-depth))
      (should (string-search "emacsvox-maths-enter"
                             (error-message-string (should-error (funcall move) :type 'user-error))))))
  (emacsvox-maths-test--session
    (should-error (emacsvox-maths-up) :type 'user-error)
    (emacsvox-maths-test--exchange (lambda () (emacsvox-maths-enter "7")))
    (delete-process process)
    (should (string-search "disconnected" (error-message-string
                                           (should-error (emacsvox-maths-up) :type 'user-error))))))

(ert-deftest emacsvox-maths-reopens-closed-output-on-the-next-answer ()
  (skip-when (get-buffer "*Spoken Math*"))
  (emacsvox-maths-test--session
    (kill-buffer output)
    (unwind-protect
        (let ((out (emacsvox-maths-test--receive "(exp \"eight\")")))
          (should (string-search "eight" (car out)))
          (should (eq (get-buffer "*Spoken Math*") (emacsvox-maths-output emacsvox-maths)))
          (should (string-search "select-object"
                                 (car (emacsvox-test--command-output #'emacsvox-maths-switch-to-output))))
          (should (derived-mode-p 'emacsvox-maths-spoken-mode))
          (should (looking-at-p "eight"))
          (should-not (cadr (emacsvox-test--command-output #'emacsvox-maths-switch-to-output))))
      (when-let* ((new (get-buffer "*Spoken Math*"))) (kill-buffer new)))))

(ert-deftest emacsvox-maths-output-setup-preserves-an-unrelated-buffer ()
  (skip-when (get-buffer "*Spoken Math*"))
  (let ((draft (generate-new-buffer "*Spoken Math*")) output)
    (unwind-protect
        (progn
          (with-current-buffer draft (insert "Unsaved draft"))
          (setq output (emacsvox-maths-setup-output))
          (should-not (eq draft output))
          (should (equal "Unsaved draft" (with-current-buffer draft (buffer-string)))))
      (when (buffer-live-p output) (kill-buffer output))
      (kill-buffer draft))))

(ert-deftest emacsvox-maths-failed-launch-does-not-connect-or-leave-a-server ()
  (let ((emacsvox-maths nil)
        (emacsvox-maths-inferior-program (expand-file-name invocation-name invocation-directory))
        (emacsvox-maths-server-program (symbol-file 'emacsvox-maths-start))
        process server)
    (pcase-dolist (`(,failure ,help) '(("Cannot find module mathjax" "npm ci")
                                      ("listen EADDRINUSE" "port 5000")))
      (cl-letf (((symbol-function 'make-comint-in-buffer)
                 (lambda (_name buffer &rest _)
                   (setq server buffer
                         process (make-pipe-process :name "failed-maths" :buffer buffer :noquery t))
                   (with-current-buffer buffer (insert failure))
                   buffer))
                ((symbol-function 'open-network-stream)
                 (lambda (&rest _) (ert-fail "Connected after a failed launch"))))
        (should (string-search help (error-message-string
                                     (should-error (emacsvox-maths-start) :type 'user-error))))
        (should-not emacsvox-maths)
        (should-not (process-live-p process))
        (should-not (buffer-live-p server))))))

(ert-deftest emacsvox-maths-protects-eww-alternative-text-and-skips-nonimages ()
  (require 'eww)
  (emacsvox-maths-test--session
    (with-temp-buffer
      (eww-mode)
      (let ((inhibit-read-only t) (shr-inhibit-images t))
        (shr-insert-document
         '(div nil (p nil "Before")
               (img ((src . "https://example.invalid/math.png") (alt . "74531286")))
               (p nil "After"))))
      (goto-char (point-min))
      (cl-letf (((symbol-function 'read-from-minibuffer)
                 (lambda (&rest _) (ert-fail "Unexpected expression prompt"))))
        (should-error (emacsvox-maths-speak-alt) :type 'user-error))
      (goto-char (text-property-not-all (point-min) (point-max) 'shr-alt nil))
      (overlay-put (make-overlay (point) (1+ (point))) 'secret t)
      (should (emacsvox-aural--marked-string-p (emacsvox-maths-guess-input)))
      (should (equal '("enter: 74531286")
                     (cadr (emacsvox-maths-test--exchange #'emacsvox-maths-speak-alt))))
      (emacsvox-test--check-live-only
       (emacsvox-maths-test--receive "(exp \"74531286\")") "74531286"))))

(provide 'emacsvox-maths-tests)
;;; emacsvox-maths-tests.el ends here

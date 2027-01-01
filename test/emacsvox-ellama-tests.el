;;; emacsvox-ellama-tests.el --- Ellama advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'package)
(package-initialize)
(require 'ellama)
(require 'ellama-context)
(require 'llm-fake)
(load (expand-file-name "../lisp/integrations/emacsvox-ellama.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-ellama-advice-is-current-and-direct ()
  "Current Ellama targets use native advice directly."
  (dolist (target emacsvox-ellama--advice-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp target))
      (should (advice-member-p function target))))
  (dolist (target emacsvox-ellama--removed-targets)
    (should-not (fboundp target))))

(ert-deftest emacsvox-ellama-request-feedback-is-target-aware ()
  "Only the matching interactive Ellama request command speaks."
  (let ((ems--interactive-fn-name 'ellama-ask-line)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push icon events)))
              ((symbol-function 'tts-speak)
               (lambda (text) (push text events))))
      (emacsvox--advice-ellama-ask-selection-after)
      (emacsvox--advice-ellama-ask-line-after))
    (should (equal (nreverse events) '(select-object "Calling LLM")))))

(ert-deftest emacsvox-ellama-chat-done-speaks-text-argument ()
  "Ellama completion feedback uses the callback's text argument."
  (let (events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push icon events)))
              ((symbol-function 'tts-speak)
               (lambda (text) (push text events))))
      (emacsvox--advice-ellama-chat-done-after "answer"))
    (should (equal (nreverse events) '(item "answer")))))

(defmacro emacsvox-ellama-test--with-chat (&rest body)
  "Run BODY with real Ellama callbacks and a local, delayed provider."
  (declare (indent 0))
  `(save-window-excursion
     (with-temp-buffer
       (switch-to-buffer (current-buffer))
       (let ((ellama-provider (make-llm-fake))
             (ellama-response-process-method 'streaming)
             (ellama--current-session nil)
             (ellama--current-session-id nil)
             (ellama-context-ephemeral nil)
             (ellama-context-global nil)
             (ellama-spinner-enabled nil)
             (ellama-session-auto-save nil)
             (ellama-session-auto-compact-enabled nil)
             (ellama-session-hide-org-quotes nil)
             (ellama-output-remove-reasoning nil)
             (ellama-chat-done-callback nil)
             (ellama-fill-paragraphs nil)
             (emacsvox-speak-messages nil)
             (voice-lock-mode t)
             partial finish)
         (cl-letf (((symbol-function 'llm-chat-streaming)
                    (lambda (_provider _prompt chunk done _error &optional _multi)
                      (setq partial chunk finish done)
                      'request)))
           ,@body)))))

(ert-deftest emacsvox-ellama-read-displayed-answer ()
  "Read marked and filtered output once, preserving all completion callbacks."
  (emacsvox-ellama-test--with-chat
    (insert "Request\n\nDraft")
    (backward-char 5)
    (let* ((calls 0) (text "Apple Pears Fold Mute RawOnly")
           (reasoning "Private thoughts")
           (ellama-chat-done-callback
            (lambda (raw)
              (should (equal text raw))
              (save-excursion
                (goto-char (point-min))
                (dolist (entry '(("Pears" secret t) ("Fold" invisible t)
                                 ("Mute" personality inaudible)))
                  (search-forward (car entry))
                  (overlay-put (make-overlay (- (point) (length (car entry))) (point))
                               (nth 1 entry) (nth 2 entry))))))
           received)
      (ellama-stream "Request"
                     :filter (lambda (s)
                               (cl-incf calls)
                               (string-replace "RawOnly" "Displayed" s))
                     :on-done (list #'ellama-chat-done (lambda (s) (setq received s))))
      (funcall partial (list :text "Apple" :reasoning reasoning))
      (let* ((out (emacsvox-test--command-output
                   (lambda () (interactive)
                     (with-temp-buffer
                       (funcall finish (list :text text :reasoning reasoning))))))
             (wire (car out)))
        (should (equal received text))
        (should (= 2 calls))
        (should (and (string-search "Apple" wire) (string-search "Displayed" wire)))
        (should-not (string-match-p
                     "Private\\|Fold\\|Mute\\|RawOnly\\|Draft\\|Request\\|User" wire))
        (emacsvox-test--check-live-only out "Pears")))))

(ert-deftest emacsvox-ellama-completion-must-match-the-displayed-answer ()
  "Accept a filled reply, and stay quiet for a missing or edited answer."
  (dolist (case '(filled empty edited deleted))
    (emacsvox-ellama-test--with-chat
      (insert "Question\n\n")
      (let* ((fill-column 16)
             (ellama-fill-paragraphs (eq case 'filled))
             (ellama-chat-done-callback (when (eq case 'deleted) (lambda (_) (erase-buffer))))
             (text (if (eq case 'empty) "" "Apple Pears and plenty more fruit")))
        (ellama-stream "Question" :on-done #'ellama-chat-done)
        (when (eq case 'edited)
          (funcall partial '(:text "Apple"))
          (goto-char (point-max))
          (insert "Draft"))
        (let ((wire (car (emacsvox-test--command-output
                          (lambda () (interactive) (funcall finish (list :text text)))))))
          (if (eq case 'filled)
              (should (and (string-search "Apple" wire) (string-search "fruit" wire)))
            (should-not (string-match-p "item\\.ogg\\|Apple\\|Draft" wire))))))))

(provide 'emacsvox-ellama-tests)
;;; emacsvox-ellama-tests.el ends here

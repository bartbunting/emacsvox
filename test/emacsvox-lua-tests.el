;;; emacsvox-lua-tests.el --- Lua advice tests -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'ert)
(require 'emacsvox-test-speech)
(require 'lua-mode)
(load
 (expand-file-name "../lisp/integrations/emacsvox-lua.el"
                   (file-name-directory (or load-file-name buffer-file-name)))
 nil nil)

(ert-deftest emacsvox-lua-advice-is-directly-registered ()
  (dolist (target '(lua-backwards-to-block-begin-or-end
                    lua-beginning-of-proc lua-end-of-proc lua-forward-sexp
                    lua-goto-matching-block lua-kill-process lua-show-process-buffer))
    (should (commandp target))
    (should (advice-member-p 'emacsvox target)))
  (dolist (target '(lua-start-process lua-search-documentation lua-send-buffer
                    lua-send-current-line lua-send-lua-region lua-send-proc lua-send-region))
    (let ((function (intern (format "emacsvox--advice-%s-after" target))))
      (should (commandp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-lua-navigation-feedback-follows-point ()
  "Keep each real Lua destination together with its movement cue."
  (with-temp-buffer
    (lua-mode)
    (insert "function apple()\n  print(17)\nend\nfunction orange() end\n")
    (goto-char (point-max))
    (dolist (cmd '(lua-end-of-proc lua-forward-sexp))
      (should-not (nth 1 (emacsvox-test--command-output cmd))))
    (let ((out (emacsvox-test--command-output #'lua-beginning-of-proc)))
      (should (= 1 (length (nth 1 out))))
      (should (string-search "large-movement" (car out)))
      (should (string-search "orange" (car out))))
    (should-not (nth 1 (emacsvox-test--command-output
                        (lambda () (interactive) (lua-beginning-of-proc)))))
    (should (bobp))
    (should-not (nth 1 (emacsvox-test--command-output #'lua-beginning-of-proc)))
    (let ((out (emacsvox-test--command-output #'lua-goto-matching-block)))
      (should (looking-at "end"))
      (should (string-search "end" (car out)))
      (should (= 1 (length (nth 1 out)))))))

(ert-deftest emacsvox-lua-process-buffer-feedback-follows-the-display ()
  "Read the displayed Lua buffer while keeping the source window selected."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (rename-buffer "LuaEditor" t)
      (lua-mode)
      (let* ((origin (selected-window)) (lua-process-buffer (generate-new-buffer "LuaOutput"))
             (proc (make-pipe-process :name "lua" :buffer lua-process-buffer :noquery t))
             (emacsvox-speak-messages nil))
        (unwind-protect
            (cl-letf (((symbol-function 'lua-get-create-process) (lambda () proc)))
              (let ((wire (car (emacsvox-test--command-output #'lua-show-process-buffer))))
                (should (eq origin (selected-window)))
                (should (get-buffer-window lua-process-buffer))
                (should (string-search "open-object" wire))
                (should (string-search "LuaOutput" wire))
                (should-not (string-search "LuaEditor" wire)))
              (let ((wire (car (emacsvox-test--command-output #'lua-kill-process))))
                (should-not (buffer-live-p (process-buffer proc)))
                (should (string-search "delete-object" wire)))
              (should-not (nth 1 (emacsvox-test--command-output #'lua-kill-process))))
          (when (process-live-p proc) (delete-process proc))
          (when (buffer-live-p lua-process-buffer) (kill-buffer lua-process-buffer)))))))

(ert-deftest emacsvox-lua-no-close-cue-for-a-dead-process-buffer ()
  "A dead buffer left by a previous process is already closed."
  (let ((lua-process-buffer (generate-new-buffer "LuaStale")))
    (kill-buffer lua-process-buffer)
    (should-not (nth 1 (emacsvox-test--command-output #'lua-kill-process)))))

(ert-deftest emacsvox-lua-send-feedback-is-target-aware ()
  (let ((ems--interactive-fn-name 'lua-send-region) events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push icon events))))
      (emacsvox--advice-lua-send-buffer-after)
      (emacsvox--advice-lua-send-region-after))
    (should (equal events '(task-done)))))

(ert-deftest emacsvox-lua-programmatic-advice-is-quiet ()
  (let (events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (&rest args) (push args events))))
      (emacsvox--advice-lua-start-process-after)
      (emacsvox--advice-lua-send-buffer-after))
    (should-not events)))

(provide 'emacsvox-lua-tests)

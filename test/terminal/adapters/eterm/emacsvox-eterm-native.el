;;; emacsvox-eterm-native.el --- Exercise shared scenarios with Emacs Term  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Code:

(require 'emacsvox-eterm-display-tests)
(require 'emacsvox-eterm-reader-tests)
(require 'emacsvox-terminal-scenarios)

(defun emacsvox-eterm-test--scenario (width height steps)
  "Run STEPS at WIDTH by HEIGHT using Term's native terminal sequences.
Translate the application's alternate-screen requests to eterm-color.
Adapt the expected arrow, private input and paste bytes.  Always check
the exact bytes that Term sends.  Its paste command also speaks once."
  (let (expected adjusted)
    (dolist (step steps)
      (pcase step
        ((pred stringp)
         (push (string-replace "\e[?1049l" "\e[47l\e8"
                               (string-replace "\e[?1049h" "\e7\e[47h" step))
               adjusted))
        (`(:password ,text)
         (setq expected (cons (concat text "\r") (concat text "\n")))
         (push step adjusted))
        (`(:paste ,text)
         (setq expected (cons (concat "\e[200~" text "\e[201~") text))
         (push step adjusted)
         (push '(:speech "Pasted terminal input") adjusted))
        (`(:sent ,bytes)
         (when expected
           (setq bytes (string-replace (car expected) (cdr expected) bytes)
                 expected nil))
         (push (list :sent (replace-regexp-in-string "\e\\[\\([ABCD]\\)" "\eO\\1" bytes))
               adjusted))
        (_ (push step adjusted))))
    (emacsvox-eterm-test--replay width height (nreverse adjusted))))

(emacsvox-terminal-test--define-suite emacsvox-eterm-native #'emacsvox-eterm-test--scenario)

(defun emacsvox-eterm-test--enter-line (provider)
  "Enter line mode with PROVIDER as the first completion source."
  (term-line-mode)
  (setq-local completion-at-point-functions (list provider #'comint-completion-at-point)))

(ert-deftest emacsvox-eterm-native-line-reset ()
  (emacsvox-terminal-test--line-reset #'emacsvox-eterm-test--scenario #'emacsvox-eterm-test--enter-line))

(provide 'emacsvox-eterm-native)
;;; emacsvox-eterm-native.el ends here

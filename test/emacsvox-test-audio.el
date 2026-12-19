;;; emacsvox-test-audio.el --- Silent test processes -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Commentary:
;; Run this setup in a dedicated test Emacs before loading Emacsvox.
;; Leave cue selection and speech submission available to assertions.

;;; Code:

(defun emacsvox-test--silence-audio (root)
  "Route feedback to the silent server under ROOT for this test process."
  (setenv "TTS_PROGRAM" (expand-file-name "servers/log-null" root))
  ;; Both local sample players and generated tones bypass the server.
  (setq-default emacsvox-play-program nil
                sox-gen-p nil)
  (setq ring-bell-function #'ignore)
  ;; Batch `ding' writes BEL without consulting `ring-bell-function'.
  (when noninteractive (fset 'ding #'ignore)))

(provide 'emacsvox-test-audio)
;;; emacsvox-test-audio.el ends here

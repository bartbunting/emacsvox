;;; emacsvox-eat-tests.el --- EAT integration suites  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Commentary:

;; Both batch and graphical runners load this entry point. Load one
;; suite instead for focused tests with the same adapter and fixtures.
;; Standalone reader and module boundary checks also run without EAT.

;;; Code:

(require 'emacsvox-eat-test-support)
(require 'emacsvox-eat-lifecycle-tests)
(require 'emacsvox-eat-observer-tests)
(require 'emacsvox-eat-reader-tests)
(require 'emacsvox-eat-adapter-tests)
(require 'emacsvox-eat-input-tests)
(require 'emacsvox-eat-editing-tests)
(require 'emacsvox-eat-completion-tests)
(require 'emacsvox-eat-shell-tests)
(require 'emacsvox-eat-interpreter-tests)
(require 'emacsvox-eat-pager-tests)
(require 'emacsvox-eat-layout-tests)
(require 'emacsvox-eat-gnu-screen-tests)
(require 'emacsvox-eat-tmux-tests)
(require 'emacsvox-eat-control-tests)
(require 'emacsvox-eat-htop-tests)
(require 'emacsvox-eat-mc-tests)
(require 'emacsvox-eat-nano-tests)
(require 'emacsvox-eat-vim-tests)
(require 'emacsvox-eat-capture-tests)
(require 'emacsvox-eat-output-tests)
(require 'emacsvox-eat-render-tests)
(require 'emacsvox-eat-review-tests)
(require 'emacsvox-eat-scheduler-tests)

(provide 'emacsvox-eat-tests)
;;; emacsvox-eat-tests.el ends here

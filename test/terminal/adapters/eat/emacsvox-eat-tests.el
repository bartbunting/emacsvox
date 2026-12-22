;;; emacsvox-eat-tests.el --- EAT integration suites  -*- lexical-binding: t; -*-
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;;; Commentary:

;; Both batch and graphical runners load this entry point. Load one
;; suite instead for focused tests with the same adapter and fixtures.
;; Standalone reader and module boundary checks also run without EAT.

;;; Code:

(require 'emacsvox-eat-test-support)
(require 'emacsvox-terminal-lifecycle-tests)
(require 'emacsvox-terminal-priority-tests)
(require 'emacsvox-terminal-replay-tests)
(require 'emacsvox-terminal-transition-tests)
(require 'emacsvox-terminal-decision-tests)
(require 'emacsvox-terminal-observer-tests)
(require 'emacsvox-terminal-reader-tests)
(require 'emacsvox-eat-adapter-tests)
(require 'emacsvox-terminal-keys-tests)
(require 'emacsvox-terminal-movement-tests)
(require 'emacsvox-terminal-input-tests)
(require 'emacsvox-terminal-editing-tests)
(require 'emacsvox-terminal-completion-tests)
(require 'emacsvox-terminal-shell-tests)
(require 'emacsvox-terminal-repl-tests)
(require 'emacsvox-terminal-pager-tests)
(require 'emacsvox-terminal-layout-tests)
(require 'emacsvox-terminal-gnu-screen-tests)
(require 'emacsvox-terminal-controls-tests)
(require 'emacsvox-terminal-tmux-tests)
(require 'emacsvox-terminal-mux-tests)
(require 'emacsvox-terminal-control-tests)
(require 'emacsvox-terminal-process-viewer-tests)
(require 'emacsvox-terminal-midnight-commander-tests)
(require 'emacsvox-terminal-nano-tests)
(require 'emacsvox-terminal-vim-tests)
(require 'emacsvox-terminal-capture-tests)
(require 'emacsvox-terminal-regions-tests)
(require 'emacsvox-terminal-output-tests)
(require 'emacsvox-terminal-render-tests)
(require 'emacsvox-terminal-results-tests)
(require 'emacsvox-terminal-recording-tests)
(require 'emacsvox-terminal-review-tests)
(require 'emacsvox-terminal-result-review-tests)
(require 'emacsvox-terminal-scheduler-tests)

(provide 'emacsvox-eat-tests)
;;; emacsvox-eat-tests.el ends here

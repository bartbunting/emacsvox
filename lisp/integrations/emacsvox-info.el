;;; emacsvox-info.el --- Speech enable Info -- -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: emacsvox, audio interface to emacs
;; URL: https://github.com/bartbunting/emacsvox

;; This file is part of Emacsvox.
;;
;; Emacsvox is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 2, or (at your option)
;; any later version.
;;
;; Emacsvox is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with Emacsvox.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; This module speech-enables the Emacs Info Reader.
;;; Code:

;;;  requires

(require 'emacsvox-preamble)
(require 'info)

;;;   Voices

(voice-setup-add-map
 '(
   (Info-emphasis voice-animate)
   (Info-strong voice-bolden)
   (Info-quoted voice-lighten)
   (info-index-match voice-animate)
   (info-title-1 voice-bolden-extra)
   (info-title-2 voice-bolden-medium)
   (info-title-3 voice-bolden)
   (info-title-4 voice-lighten)
   (info-header-node voice-smoothen)
   (info-header-xref voice-brighten)
   (info-node voice-monotone-extra)
   (info-xref voice-animate-extra)
   (info-menu-star voice-brighten)
   (info-menu-header voice-bolden)
   (info-xref-visited voice-animate-medium)))

;;;  advice

(defcustom  emacsvox-info-select-node-speak-chunk 'screenfull
  "Specifies how much of the selected node gets spoken.
Possible values are:
screenfull  -- speak the displayed screen
node -- speak the entire node."
  :type '(menu-choice
          (const :tag "First screenfull" screenfull)
          (const :tag "Entire node" node))
  :group 'emacsvox-info)

(defvar emacsvox-speak--passage-icon)
(declare-function emacsvox-speak--buffer "emacsvox-speak" (arg &optional icon))
(declare-function emacsvox--present-code-line "emacsvox-advice-editing"
                  (module icon &optional phase))

(defun emacsvox-info--page-end (window)
  "Return the end of a WINDOW full of display lines starting at point."
  (save-excursion
    (vertical-motion (max 1 (window-body-height window)) window)
    (point)))

(defun emacsvox-info--screen ()
  "Return the displayed page, including partial lines at the edges."
  (let ((window (get-buffer-window (current-buffer) 'visible)))
    ;; Scrolling across nodes can leave the old window start outside
    ;; the new restriction until Emacs next updates the display.
    (when (and window (not noninteractive)
               (not (pos-visible-in-window-p (point) window t)))
      (let ((executing-kbd-macro nil)) (redisplay t)))
    (let ((start (and window (window-start window)))
          (end (and window (window-end window t))))
      (if (and start end (<= (point-min) start) (< start end) (<= end (point-max)))
          (cons start end)
        (cons (point) (emacsvox-info--page-end window))))))

(defun emacsvox-info-speak-current-window ()
  "Speak current window in info buffer."
  (emacsvox-speak-region
   (point) (emacsvox-info--page-end (get-buffer-window (current-buffer)))))

(defun emacsvox-info-visit-node ()
  "Apply requested action upon visiting a node."
  (pcase emacsvox-info-select-node-speak-chunk
    ('screenfull
     (let ((emacsvox-speak--passage-icon 'open-object))
       (emacsvox-info-speak-current-window)))
    ('node (emacsvox-speak--buffer nil 'open-object))
    (_ (emacsvox--present-code-line 'info 'open-object))))

(defun emacsvox-info--position ()
  "Identify the current window, manual, node and position."
  (list (selected-window) (window-buffer) Info-current-file Info-current-node (window-point)))

(defvar emacsvox-info--lookup-window nil
  "Set to pending during a lookup, then to the window following the link.")

(defun emacsvox-info--move (target original &rest args)
  "Read a node, reference or page actually reached by TARGET.
ORIGINAL can leave the node unchanged, for example on an undefined key.
A scroll can expose another page without moving point.  Preserve ARGS
and the command's return value."
  (if (not (ems-interactive-p target))
      (prog1 (apply original args)
        (when (and (eq target 'Info-follow-nearest-node)
                   (eq emacsvox-info--lookup-window 'pending))
          (setq emacsvox-info--lookup-window (selected-window))))
    (let ((before (emacsvox-info--position)) (start (window-start)))
      (prog1 (apply original args)
        (with-current-buffer (window-buffer)
          (when (derived-mode-p 'Info-mode)
            (let ((moved (not (equal before (emacsvox-info--position)))))
              (cond
               ((memq target '(Info-scroll-up Info-scroll-down))
                (when (or moved (/= start (window-start)))
                  (let ((emacsvox-speak--passage-icon 'scroll)
                        (range (emacsvox-info--screen)))
                    (emacsvox-speak-region (car range) (cdr range)))))
               ((not moved) nil)
               ((memq target '(Info-next-reference Info-prev-reference))
                (emacsvox--present-code-line 'info 'large-movement))
               (t (emacsvox-info-visit-node))))))))))

(dolist (target
         '(info info-other-window info-apropos info-display-manual info-emacs-manual info-emacs-bug
           Info-follow-reference Info-goto-node Info-top-node Info-final-node Info-up
           Info-goto-emacs-key-command-node Info-goto-emacs-command-node
           Info-history Info-virtual-index Info-directory Info-help Info-toc
           Info-nth-menu-item Info-next-menu-item Info-last-menu-item
           Info-menu Info-follow-nearest-node Info-history-back Info-history-forward
           Info-last Info-next-preorder Info-last-preorder
           Info-backward-node Info-forward-node Info-next Info-prev
           Info-scroll-up Info-scroll-down Info-next-reference Info-prev-reference))
  (advice-add target :around (apply-partially #'emacsvox-info--move target)
              '((name . emacsvox))))

(defun emacsvox-info--lookup (original &rest args)
  "Read the definition after ORIGINAL finishes positioning it.
Pass ARGS through and preserve the window selected by the command.
Visiting an index while building the completion cache is silent."
  (if (not (and (memq ems--interactive-fn-name
                      '(info-lookup-symbol info-lookup-file help-goto-info help-goto-lispref-info))
                (ems-interactive-p ems--interactive-fn-name)))
      (apply original args)
    (let ((emacsvox-info--lookup-window 'pending))
      (prog1 (apply original args)
        (when (window-live-p emacsvox-info--lookup-window)
          (with-selected-window emacsvox-info--lookup-window
            (when (derived-mode-p 'Info-mode)
              (emacsvox--present-code-line 'info 'search-hit))))))))

(advice-add 'info-lookup :around #'emacsvox-info--lookup '((name . emacsvox)))

(defvar emacsvox--message-presenter)
(defvar ems--message-filter)
(declare-function emacsvox-speak--present-physical-line "emacsvox-speak")

(defun emacsvox-info--notice (text)
  "Return TEXT when ordinary status messages are spoken."
  (when (and emacsvox-speak-messages (not inhibit-message)
             (not (and (bound-and-true-p ems--message-filter)
                       (string-match-p ems--message-filter text))))
    text))

(defun emacsvox-info--summary (original &rest args)
  "Read each summary page while ORIGINAL waits for a key.
Keep the Space prompt with the relevant page and preserve ARGS.
The Help buffer disappears as soon as the command returns."
  (if (not (ems-interactive-p 'Info-summary))
      (apply original args)
    (let* ((outer emacsvox--message-presenter) (cue 'help)
           (emacsvox--message-presenter
            (lambda (arguments text)
              (or (and outer (funcall outer arguments text))
                  (when (and (derived-mode-p 'help-mode)
                             (member text '("Type Space to see more" "Type Space to return to Info")))
                    (let ((range (emacsvox-info--screen)))
                      (emacsvox-aural--submit-passage
                       (concat (emacsvox-aural-source-substring (car range) (cdr range))
                               (when (emacsvox-info--notice text) (concat "\n" text)))
                       cue))
                    (setq cue 'scroll)
                    t)))))
      (apply original args))))

(advice-add 'Info-summary :around #'emacsvox-info--summary '((name . emacsvox)))

(defun emacsvox-info--search (target original &rest args)
  "Read the match reached by TARGET, preserving ORIGINAL's result and ARGS.
A first repeat can call Info-search interactively to ask for a pattern."
  (if (or (not (ems-interactive-p target))
          (and (eq target 'Info-search-next) (null Info-search-history)))
      (apply original args)
    (let ((before (emacsvox-info--position)))
      (prog1 (apply original args)
        (unless (equal before (emacsvox-info--position))
          (emacsvox--present-code-line 'info 'search-hit))))))

(defun emacsvox-info--index (target original &rest args)
  "Read the index match and the actual line selected by TARGET.
Combine the match count from ORIGINAL with the destination.  A wrap
warning is a separate outcome.  Preserve ARGS and the return value."
  (if (not (ems-interactive-p target))
      (apply original args)
    (let* ((before (emacsvox-info--position))
           (outer emacsvox--message-presenter)
           found notice
           (emacsvox--message-presenter
            (lambda (arguments text)
              (or (and outer (funcall outer arguments text))
                  (when (and (equal (car arguments) "Found `%s' in %s.  %s")
                             (stringp text))
                    (setq found t notice (emacsvox-info--notice text))
                    t)))))
      (prog1 (apply original args)
        (cond
         (found
          (emacsvox-aural-call-with-submission
           #'emacsvox-speak--present-physical-line
           :arguments (list nil (list (emacsvox-aural-compatibility-icon 'search-hit))
                            nil notice)
           :module 'info :occasion 'navigation :facts '(:events (focus-entered))))
         ;; An empty topic opens the index itself.
         ((and (eq target 'Info-index) (equal (car args) "")
               (not (equal before (emacsvox-info--position))))
          (emacsvox-info-visit-node)))))))

(dolist (target '(Info-search Info-search-next Info-search-backward))
  (advice-add target :around (apply-partially #'emacsvox-info--search target)
              '((name . emacsvox))))

(dolist (target '(Info-index Info-index-next))
  (advice-add target :around (apply-partially #'emacsvox-info--index target)
              '((name . emacsvox))))

;;;###autoload
(defun emacsvox-info-wizard (node-spec)
  "Read a node spec from the minibuffer and launch
Info-goto-node.
See documentation for command `Info-goto-node' for details on
node-spec."
  (interactive
   (list
    (let ((completion-ignore-case t)
          (f nil)
          (n nil))
      (info-initialize)
      (setq f (completing-read "File: " (info--manual-names nil) nil t))
      (setq n (completing-read "Node: " (Info-build-node-completions f)))
      (format "(%s)%s" f n))))
  (Info-goto-node node-spec)
  (emacsvox-info-visit-node))

;;;  Info: Section navigation
;; Use property info-title-* to move across section titles.
(defvar emacsvox-info--title-faces
  '(info-title-1 info-title-2 info-title-3 info-title-4 info-menu-header)
  "Faces that identify section titles.")

(defun emacsvox-info-next-section ()
  "Move forward to next section in this node."
  (interactive)
  (let ((target nil))
    (save-excursion
      (while (and (null target)
                  (not (eobp)))
        (goto-char
         (next-single-property-change (point)  'face nil (point-max)))
        (when
            (memq (get-text-property (point) 'face) emacsvox-info--title-faces)
          (setq target (point)))))
    (cond
     (target
      (goto-char target)
      (emacsvox--present-code-line 'info 'large-movement))
     (t (message "No more sections in this node")))))

(defun emacsvox-info-previous-section ()
  "Move backward to previous section in this node."
  (interactive)
  (let ((target nil))
    (save-excursion
      (while (and (null target)
                  (not (bobp)))
        (goto-char
         (previous-single-property-change (point)  'face nil (point-min)))
        (when
            (memq (get-text-property (point) 'face) emacsvox-info--title-faces)
          (setq target (line-beginning-position)))))
    (cond
     (target
      (goto-char target)
      (emacsvox--present-code-line 'info 'large-movement))
     (t (message "No previous section in this node")))))

;;;  Speak header line if hidden

(defvar Info-use-header-line)
(defvar Info-header-line)

(defun emacsvox-info-speak-header ()
  "Speak info header line."
  (interactive)
  (if-let* ((header (or (and Info-use-header-line
                              (get-text-property (point-min) 'header-line))
                         (bound-and-true-p Info-header-line)))
            ((stringp header)))
      ;; Info doubles percent signs for mode line formatting.
      (emacsvox-aural-submit
       (replace-regexp-in-string "%%" "%" header t t)
       :module 'info :occasion 'inspection
       :interruption-policy (if tts-stop-immediately 'lane 'none))
    (save-excursion
      (goto-char (point-min))
      (emacsvox-speak-line))))

;;; Hook:
(add-hook
 'Info-mode-hook
 'emacsvox-pronounce-toggle-dictionaries)

;;;  keymaps

(cl-declaim (special Info-mode-map))
(define-key Info-mode-map "T" 'emacsvox-info-speak-header)
(define-key Info-mode-map "'" 'emacsvox-speak-rest-of-buffer)
(define-key Info-mode-map "\M-n" 'emacsvox-info-next-section)
(define-key Info-mode-map "\M-p" 'emacsvox-info-previous-section)

(provide  'emacsvox-info)

;;; emacsvox-info.el ends here

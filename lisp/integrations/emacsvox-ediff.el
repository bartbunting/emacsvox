;;; emacsvox-ediff.el --- Speech enable  ediff -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1995 by .
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: emacsvox, audio interface to emacs, Comparing files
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

;; Ediff provides a nice visual interface to diff. ;;;Comparing and
;; patching files is easy with ediff when you can see the screen.
;; ;;;This module provides Emacsvox extensions to work fluently
;; ;;;with ediff. Try it out, it's an excellent example of why
;; Emacsvox is better than a traditional screenreader. This module
;; was originally written to interface to the old ediff.el bundled
;; with GNU Emacs 19.28 and earlier. It has been updated to work
;; with the newer and much larger ediff system found in Emacs 19.29
;; and later.
;; 
;; When using under modern versions of Emacs, I recommend setting
;; (setq ediff-window-setup-function 'ediff-setup-windows-plain)
;; so that Emacs always displays Ediff windows in a single frame.
;;; Code:

;;; Forward variable declarations:

(defvar ediff-current-difference)
(defvar ediff-difference-vector-A)
(defvar ediff-difference-vector-B)
(defvar ediff-difference-vector-C)
(defvar ediff-number-of-differences)

;;;  required:
(eval-when-compile (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-advice-editing)
(require 'voice-setup)
(require 'ediff)

;;;  Map faces to voices.

(voice-setup-add-map
 '(
   (ediff-current-diff-A voice-smoothen)
   (ediff-current-diff-B voice-brighten)
   (ediff-current-diff-C voice-lighten)
   (ediff-current-diff-Ancestor voice-lighten-extra)
   (ediff-fine-diff-A voice-overlay-1)
   (ediff-fine-diff-B voice-overlay-2)
   (ediff-fine-diff-C voice-overlay-3)
   (ediff-fine-diff-Ancestor voice-overlay-4)
   (ediff-even-diff-A voice-brighten)
   (ediff-even-diff-B voice-smoothen)
   (ediff-even-diff-C voice-monotone-extra)
   (ediff-even-diff-Ancestor voice-monotone-extra)
   (ediff-odd-diff-A voice-smoothen)
   (ediff-odd-diff-B voice-brighten)
   (ediff-odd-diff-C voice-monotone-extra)
   (ediff-odd-diff-Ancestor voice-lighten)
   ))

;;;  Helper functions:

(defvar emacsvox-ediff-control-buffer nil
  "Holds the control buffer for the most recent ediff")
;; Please tell me what control buffer you're using--

(defun emacsvox--advice-ediff-setup-control-buffer-after
    (control-buffer &rest _)
  "Remember CONTROL-BUFFER as the most recent Ediff control panel."
  (setq emacsvox-ediff-control-buffer control-buffer))

(advice-add
 'ediff-setup-control-buffer :after
 #'emacsvox--advice-ediff-setup-control-buffer-after
 '((name . emacsvox--advice-ediff-setup-control-buffer-after)))

(defsubst emacsvox-ediff-control-panel ()
  
  emacsvox-ediff-control-buffer)

(defun emacsvox-ediff-difference-a-overlay (n)
  (cl-assert (< n ediff-number-of-differences) t
             "There are only %s differences"
             ediff-number-of-differences)
  (aref (aref ediff-difference-vector-A n) 0))

(defun emacsvox-ediff-difference-b-overlay (n)
  (cl-assert (< n ediff-number-of-differences) t
             "There are only %s differences"
             ediff-number-of-differences)
  (aref (aref ediff-difference-vector-B n) 0))

(defun emacsvox-ediff-difference-c-overlay (n)
  (cl-assert (< n ediff-number-of-differences) t
             "There are only %s differences"
             ediff-number-of-differences)
  (aref (aref ediff-difference-vector-C n) 0))

(defun emacsvox-ediff-fine-difference-a-overlays (n)
  (cl-assert (< n ediff-number-of-differences) t
             "There are only %s differences"
             ediff-number-of-differences)
  (aref (aref ediff-difference-vector-A n) 1))

(defun emacsvox-ediff-fine-difference-b-overlays (n)
  (cl-assert (< n ediff-number-of-differences) t
             "There are only %s differences"
             ediff-number-of-differences)
  (aref (aref ediff-difference-vector-B n) 1))

(defun emacsvox-ediff-fine-difference-c-overlays (n)
  (cl-assert (< n ediff-number-of-differences) t
             "There are only %s differences"
             ediff-number-of-differences)
  (aref (aref ediff-difference-vector-C n) 1))

(defun emacsvox-ediff-difference-fine-diff (difference)
  (aref difference 2))

;;;  Diff Overlay Accessors:

(defun emacsvox-ediff-diff-overlay-from-difference (diff counter)
  (aref (aref diff counter) 0))

(defun emacsvox-ediff-fine-overlays-from-difference (diff counter)
  (aref (aref diff counter) 1))

;;;  Setup Ediff Hook

(add-hook
 'ediff-startup-hook
 #'(lambda ()
     
     (setq voice-lock-mode t
           ediff-window-setup-function 'ediff-setup-windows-plain)
     (define-key
      ediff-mode-map "." 'emacsvox-ediff-speak-current-difference)))

;;;  Speak an ediff difference:

;; To speak an ediff difference,
;; First announce difference a and speak it.
;; If you see keyboard activity, shut up
;; and offer to speak difference b.

(defvar emacsvox-ediff--moving nil
  "Non-nil while reading a newly selected difference.")

(defun emacsvox-ediff-speak-difference (n)
  "Speak a difference chunk"
  (let ((a-overlay (emacsvox-ediff-difference-a-overlay n))
        (b-overlay (emacsvox-ediff-difference-b-overlay n))
        (occasion (if emacsvox-ediff--moving 'navigation 'inspection)))
    (emacsvox-aural-submit
     (concat "Difference ai " (emacsvox-overlay-get-text a-overlay))
     :module 'ediff :occasion occasion
     :delivery-policy 'ordered :interruption-policy 'lane
     :facts (when emacsvox-ediff--moving '(:events (focus-entered)))
     :compatibility-actions
     (list (emacsvox-aural-compatibility-icon
            (if emacsvox-ediff--moving 'large-movement 'select-object))))
    (let ((tts-stop-immediately nil))
      (sit-for 2)
      ;; Function keys and arrows produce a vector instead of a string.
      (unless (eq (elt (read-key-sequence "Press any key to continue") 0) ?\C-g)
        (tts-stop 'all)
        (emacsvox-aural-submit
         (concat "Difference B " (emacsvox-overlay-get-text b-overlay))
         :module 'ediff :occasion occasion
         :delivery-policy 'ordered :interruption-policy 'none)))))

(defun emacsvox-ediff-speak-current-difference ()
  "Speak the current difference"
  (interactive)
  (ediff-barf-if-not-control-buffer)
  (unless (> ediff-number-of-differences 0)
    (user-error "%s" ediff-NO-DIFFERENCES))
  (emacsvox-ediff-speak-difference
   (max 0 (min ediff-current-difference (1- ediff-number-of-differences)))))

;;;  Advice:

(defmacro emacsvox-ediff--define-advice (target where &rest body)
  "Define direct WHERE advice for interactive Ediff TARGET."
  (declare (indent 2))
  (let ((function
         (intern (format "emacsvox--advice-%s-%s"
                         target
                         (substring (symbol-name where) 1)))))
    `(progn
       (defun ,function (&rest _)
         ,(format "Provide spoken feedback %s `%s'." where target)
         (when (ems-interactive-p ',target)
           ,@body))
       (advice-add
        ',target ,where #',function
        '((name . ,function))))))

(emacsvox-ediff--define-advice ediff-toggle-help :after
  (emacsvox-icon 'help))

(defun emacsvox-ediff--move (target original &rest args)
  "Read a difference selected by TARGET through ORIGINAL with ARGS.
Ediff uses a position outside the list for each boundary.  Leave
those positions alone so the next keystroke still goes to Ediff."
  (if (not (ems-interactive-p target)) (apply original args)
    (let ((before ediff-current-difference))
      (prog1 (apply original args)
        (when (and (ediff-valid-difference-p)
                   (not (equal before ediff-current-difference)))
          (let ((emacsvox-ediff--moving t))
            (emacsvox-ediff-speak-current-difference)))))))

(dolist (target '(ediff-next-difference ediff-previous-difference
                  ediff-jump-to-difference ediff-jump-to-difference-at-point))
  (advice-add target :around (apply-partially #'emacsvox-ediff--move target)
              '((name . emacsvox))))

(declare-function emacsvox-speak--protect-path "emacsvox-speak-status" (path &optional basename))

(defun emacsvox-ediff--variant-name (buffer)
  "Return the file or buffer label that Ediff prints for BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (if buffer-file-name (emacsvox-speak--protect-path buffer-file-name)
        (emacsvox-aural--source-name nil t)))))

(defun emacsvox-ediff--status (variants)
  "Keep speech marks on the printed names of VARIANTS in the status buffer."
  (save-excursion
    (goto-char (point-min))
    (with-silent-modifications
      (while (re-search-forward (rx bol (or "File" "Buffer") " " (group (any "ABC"))
                                    " = " (group (+ nonl)) eol) nil t)
        (when-let* ((name (nth (- (char-after (match-beginning 1)) ?A) variants)))
          (emacsvox--mark-printed-value (match-beginning 2) (match-end 2) name))))))

(emacsvox-ediff--define-advice ediff-status-info :after
  (when-let* ((status (get-buffer ediff-msg-buffer)))
    (let ((variants (mapcar #'emacsvox-ediff--variant-name
                            (list ediff-buffer-A ediff-buffer-B ediff-buffer-C))))
      (with-current-buffer status
        (emacsvox-ediff--status variants)
        (emacsvox-speak-buffer)))))

(declare-function emacsvox-speak--echo-result "emacsvox-speak-status")

(defun emacsvox-ediff--scroll (target original &rest args)
  "Report the windows that TARGET actually scrolls through ORIGINAL with ARGS."
  (if (not (ems-interactive-p target)) (apply original args)
    (let* ((across (eq target 'ediff-scroll-horizontally))
           (position (if across #'window-hscroll #'window-start))
           (views (cl-loop for window in (list ediff-window-A ediff-window-B
                                               ediff-window-C ediff-window-Ancestor)
                           for name in '("A" "B" "C" "Ancestor")
                           when (window-live-p window)
                           collect (list window name (funcall position window))))
           moved direction)
      (prog1 (apply original args)
        ;; Ediff catches scroll errors in each window independently.  A
        ;; negative prefix can also reverse the direction of the key.
        (pcase-dolist (`(,window ,name ,before) views)
          (when (window-live-p window)
            (let ((after (funcall position window)))
              (unless (= after before)
                (push name moved)
                (setq direction (if across
                                    (if (> after before) "left" "right")
                                  (if (> after before) "up" "down")))))))
        (when moved
          (emacsvox-speak--echo-result
           'ediff
           (if (cdr moved)
               (format "Scrolled %s buffers %s and %s" direction
                       (string-join (reverse (cdr moved)) ", ") (car moved))
             (format "Scrolled %s buffer %s" direction (car moved)))
           '(:events (focus-entered)) 'navigation 'scroll))))))

(dolist (target '(ediff-scroll-vertically ediff-scroll-horizontally))
  (advice-add target :around (apply-partially #'emacsvox-ediff--scroll target)
              '((name . emacsvox))))

(defun emacsvox-ediff--split (original &rest args)
  "Report the new split only when ORIGINAL changes it with ARGS."
  (let ((before ediff-split-window-function))
    (prog1 (apply original args)
      (when (and (ems-interactive-p 'ediff-toggle-split)
                 (not (eq before ediff-split-window-function)))
        (message "Split Ediff windows %s"
                 (if (eq ediff-split-window-function 'split-window-vertically)
                     "vertically" "horizontally"))))))

(advice-add 'ediff-toggle-split :around #'emacsvox-ediff--split '((name . emacsvox)))

(emacsvox-ediff--define-advice ediff-recenter :after
  (emacsvox-speak--echo-result
   'ediff "Refreshed the Ediff display" '(:events (operation-completed))
   'state-change 'select-object))

;;; Session list

(declare-function emacsvox-speak--destination "emacsvox-speak-status")
(declare-function ediff-get-meta-overlay-at-pos "ediff-mult" (position))
(declare-function ediff-get-meta-info "ediff-mult" (buffer point &optional noerror))

(defun emacsvox-ediff--protect-session (start end session &rest _)
  "Keep title marks on the registry entry for SESSION from START to END."
  (when (buffer-live-p session)
    (let ((buffers (with-current-buffer session
                     (list session ediff-buffer-A ediff-buffer-B ediff-buffer-C)))
          (case-fold-search nil))
      (save-match-data
        (save-excursion
          (goto-char start)
          (with-silent-modifications
            (dolist (buffer buffers)
              (when-let* (((buffer-live-p buffer))
                          (name (emacsvox-aural--source-name buffer t))
                          ((search-forward name end t)))
                (emacsvox--mark-printed-value (match-beginning 0) (point) name)))))))))

(advice-add 'ediff-set-meta-overlay :after #'emacsvox-ediff--protect-session
            '((name . emacsvox)))

(defun emacsvox-ediff--meta (target original &rest args)
  "Read the complete entry reached by TARGET through ORIGINAL with ARGS."
  (let ((before (point)))
    (prog1 (apply original args)
      (when (and (ems-interactive-p target) (/= before (point)))
        (if-let* ((entry (ediff-get-meta-overlay-at-pos (point))))
            (emacsvox-aural-submit
             (string-trim (emacsvox-overlay-get-text entry))
             :module 'ediff :occasion 'navigation :facts '(:events (focus-entered))
             :compatibility-actions (list (emacsvox-aural-compatibility-icon 'select-object 'after)))
          (emacsvox-speak-line))))))

(dolist (target '(ediff-previous-meta-item ediff-next-meta-item))
  (advice-add target :around (apply-partially #'emacsvox-ediff--meta target)
              '((name . emacsvox))))

(defun emacsvox-ediff--activate (original &rest args)
  "Identify the session displayed by ORIGINAL with ARGS.
The registry can stay selected on a separate frame."
  (if (not (ems-interactive-p 'ediff-registry-action)) (apply original args)
    (let ((session (ediff-get-meta-info (ediff-event-buffer last-command-event)
                                        (ediff-event-point last-command-event) t)))
      (prog1 (apply original args)
        (when-let* (((buffer-live-p session))
                    (window (get-buffer-window session t)))
          (with-selected-window window
            (emacsvox-speak--destination 'open-object)))))))

(advice-add 'ediff-registry-action :around #'emacsvox-ediff--activate '((name . emacsvox)))

(defun emacsvox-ediff--show-registry (original &rest args)
  "Welcome a new registry view and let Ediff report an existing one."
  (let ((shown (and (buffer-live-p ediff-registry-buffer)
                    (get-buffer-window ediff-registry-buffer 'visible))))
    (prog1 (apply original args)
      (when (and (ems-interactive-p 'ediff-show-registry) (not shown)
                 (get-buffer-window ediff-registry-buffer t))
        (emacsvox-speak--echo-result
         'ediff "Welcome to the Ediff registry" '(:events (focus-entered))
         'navigation 'open-object)))))

(advice-add 'ediff-show-registry :around #'emacsvox-ediff--show-registry '((name . emacsvox)))

(emacsvox-ediff--define-advice ediff-toggle-filename-truncation :after
  (message "File name truncation %s" (if ediff-meta-truncate-filenames "on" "off")))

;;; Hooks:

(add-hook
 'ediff-mode-hook
 #'(lambda ()
     (emacsvox-speak-mode-line)
     (emacsvox-icon 'open-object)))

(provide 'emacsvox-ediff)
;;;  emacs local variables

;;; emacsvox-ediff.el ends here

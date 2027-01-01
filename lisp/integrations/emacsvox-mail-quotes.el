;;; emacsvox-mail-quotes.el --- Quotation depth in mail -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Emacsvox contributors
;; Maintainer: Emacsvox contributors
;; Keywords: accessibility, multimedia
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

;; Capture depth in the speech copy.  Gnus assigns colours to the
;; prefixes it has seen, and a single Notmuch overlay can span several
;; depths.  Neither reliably identifies how far back a reply goes.

;;; Code:

(require 'emacsvox-preamble)
(require 'emacsvox-aural-provider-workflows)
(require 'emacsvox-aural-source)

(defvar mail-header-separator)
(declare-function article-goto-body "gnus-art" ())

(defvar shr-external-rendering-functions)
(declare-function shr-tag-blockquote "shr" (dom))

(defun emacsvox-mail-quotes--blockquote (renderer property dom)
  "Use RENDERER for DOM, then count this quotation around its children.
When PROPERTY is non-nil, mark the whole passage for folding as well."
  (let ((start (point)))
    (funcall renderer dom)
    (let ((end (point)))
      (save-excursion
        (goto-char start)
        (skip-chars-forward "\n" end)
        (when property (put-text-property (point) end property t))
        ;; SHR finishes inner quotations first.
        (while (< (point) end)
          (let ((next (next-single-property-change (point) 'emacsvox-mail-quote-depth nil end)))
            (put-text-property (point) next 'emacsvox-mail-quote-depth
                               (1+ (or (get-text-property (point) 'emacsvox-mail-quote-depth) 0)))
            (goto-char next)))))))

(defun emacsvox-mail-quotes--render-html (original args &optional property)
  "Retain nested quotation depths while ORIGINAL renders HTML with ARGS.
Use PROPERTY for a reader that folds each outer quotation as one block."
  (require 'shr)
  (let* ((renderer (or (cdr (assq 'blockquote shr-external-rendering-functions))
                       #'shr-tag-blockquote))
         (shr-external-rendering-functions
          (cons (cons 'blockquote (apply-partially #'emacsvox-mail-quotes--blockquote
                                                  renderer property))
                shr-external-rendering-functions)))
    (apply original args)))

(defun emacsvox-mail-quotes--body (module)
  "Find the body of a message in MODULE without treating headers as replies."
  (goto-char (point-min))
  (pcase module
    ('message (re-search-forward (concat "^" (regexp-quote mail-header-separator) "\n") nil t))
    ('gnus (when (article-goto-body) (point)))
    ;; Each Notmuch message in a thread identifies its own MIME parts.
    ('notmuch (point-min))))

(defun emacsvox-mail-quotes--depth (module)
  "Return the depth at point in MODULE's body, or nil outside a quotation."
  (let* ((part (and (eq module 'notmuch) (get-text-property (point) :notmuch-part)))
         (rendered (get-text-property (point) 'emacsvox-mail-quote-depth))
         (draft (eq module 'message)))
    (unless (plist-get part :filename)
      (if (or (and rendered (not draft))
              (and (eq module 'notmuch)
                   (not (equal (plist-get part :content-type) "text/plain"))))
          rendered
        (save-excursion
          (let ((start (point)) (depth 0))
            (beginning-of-line)
            (skip-chars-forward " \t")
            (while (and (eq (char-after) ?>)
                        (not (get-text-property (point) 'emacsvox-mail-quote-depth))
                        (not (emacsvox-aural--concealed-at-p (point))))
              (cl-incf depth)
              (forward-char)
              (skip-chars-forward " \t"))
            ;; Quoting rendered HTML in a draft adds a marker outside
            ;; the existing quotation.  Give its indentation the same
            ;; level as the first word, even when reading a single word.
            (when (and draft (<= start (point)) (not (eolp)))
              (setq rendered (or rendered
                                 (get-text-property (point) 'emacsvox-mail-quote-depth))))
            (cl-incf depth (or rendered 0))
            (when (> depth 0) depth)))))))

(defun emacsvox-mail-quotes--keep-inline-voice (text pos end)
  "Keep the active inline voice in quoted TEXT from POS to END.
A citation overlay can supply both a higher-priority face and its
matching personality.  Look past those to the link or emphasis below it."
  (when (emacsvox-aural-compatibility-voice-enabled-p)
    ;; The selection does not mark emphasis within the quotation.  Keep
    ;; the original snapshot for presentation rules and muted selections.
    (let* ((snapshot
            (cl-remove-if
             (lambda (record)
               (and (eq (plist-get record :source) 'overlay)
                    (eq (plist-get record :face) 'region)))
             (get-text-property pos emacsvox-aural-source-faces-property text)))
           (active (emacsvox-aural--string-style text pos snapshot))
           (faces (emacsvox-aural--source-face-names snapshot))
           citation inline)
      (dolist (face faces)
        (when-let* ((voice (tts-get-voice-for-face face)))
          (if (or (memq face '(message-cited-text notmuch-wash-cited-text))
                  (string-match-p (rx bos (or "gnus-cite-" "message-cited-text-")
                                      (+ digit) eos)
                                  (symbol-name face)))
              (push voice citation)
            (unless inline (setq inline voice)))))
      (cond
       ((or (emacsvox-aural-voice-inaudible-p active)
            (not (memq active citation)))
        active)
       (inline
        ;; Only change the speech copy.  Keep the face provenance for rules.
        (put-text-property pos end 'personality inline text)
        inline)))))

(defun emacsvox-mail-quotes--annotate (text start end module depth object)
  "Annotate one range of TEXT from START to END in MODULE at DEPTH.
OBJECT groups the quotation across changes of face."
  (let ((level (min depth (length emacsvox-aural--mail-quote-voices))))
    (while (< start end)
      (let* ((next (next-property-change start text end))
             (facts (get-text-property start emacsvox-aural-facts-property text))
             (local (append (list :role 'message-part :message-part-kind 'quotation
                                  :level depth :mail-quote-level level)
                            (unless (emacsvox-mail-quotes--keep-inline-voice text start next)
                              '(:mail-quote-prose t)))))
        (unless (get-text-property start 'emacsvox-aural--masked-password text)
          (add-text-properties
           start next
           (list emacsvox-aural-facts-property
                 (if facts (emacsvox-aural-merge-facts local facts) local)
                 emacsvox-aural-module-property
                 (or (get-text-property start emacsvox-aural-module-property text) module)
                 emacsvox-aural-object-property
                 (or (get-text-property start emacsvox-aural-object-property text) object))
           text))
        (setq start next)))))

(defun emacsvox-mail-quotes--capture (original start end &optional buffer)
  "Preserve quotation depth when ORIGINAL copies START to END in BUFFER.
Inspect the whole line even for a word or a narrowed region.  Annotate
only the text being read."
  (let ((text (funcall original start end buffer)))
    (with-current-buffer (or buffer (current-buffer))
      (when-let* ((module (cond ((derived-mode-p 'message-mode) 'message)
                                ((derived-mode-p 'gnus-article-mode) 'gnus)
                                ((derived-mode-p 'notmuch-show-mode) 'notmuch)))
                  ((< 0 (length text))))
        (save-excursion
          (save-match-data
            (save-restriction
              (widen)
              (when-let* ((body (emacsvox-mail-quotes--body module)))
                (let ((base (min start end)) (limit (max start end))
                      (inhibit-field-text-motion t) object previous)
                  (goto-char (max base body))
                  (while (< (point) limit)
                    (let* ((stop (min limit (line-beginning-position 2)))
                           (next (next-single-property-change
                                  (point) 'emacsvox-mail-quote-depth nil stop))
                           (depth (emacsvox-mail-quotes--depth module)))
                      (when depth
                        (unless (equal previous depth)
                          (setq object (list 'mail-quotation depth (point))))
                        (emacsvox-mail-quotes--annotate
                         text (- (point) base) (- next base) module depth object))
                      (setq previous depth)
                      (goto-char next))))))))))
    text))

(advice-add 'emacsvox-aural-source-substring :around #'emacsvox-mail-quotes--capture)

(provide 'emacsvox-mail-quotes)
;;; emacsvox-mail-quotes.el ends here

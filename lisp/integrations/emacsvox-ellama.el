;;; emacsvox-ellama.el --- Speech-enable ELLAMA  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop ellama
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
;;; ELLAMA ==  Emacs LLM Interaction.
;; ellama uses package llm, and this module speech-enables ellama.

;;; Code:

;;   Required modules:

(eval-when-compile  (require 'cl-lib))
(require 'emacsvox-preamble)
(require 'emacsvox-input-protection)

;;;  Interactive Commands:
(declare-function ellama--default-stream-filter "ext:ellama" (buffer))
(declare-function ellama--run-done-callback "ext:ellama" (donecb text))

(defvar emacsvox-ellama--reply nil
  "Displayed answer bounds during completion, or `empty' for no match.")

(defun emacsvox-ellama--match-reply (rendered)
  "Move back over RENDERED, allowing paragraph filling to change spaces."
  (let ((start (- (point) (length rendered))))
    (if (and (>= start (point-min))
             (equal rendered (buffer-substring-no-properties start (point))))
        (goto-char start)
      (cl-loop for word in (nreverse (split-string rendered "[ \t\r\n]+" t))
               for first = t then nil
               always (and (or first (< (skip-chars-backward " \t\r\n") 0))
                           (let ((beg (- (point) (length word))))
                             (and (>= beg (point-min))
                                  (equal word (buffer-substring-no-properties beg (point)))
                                  (goto-char beg))))))))

(defun emacsvox-ellama--reply-bounds (end input rendered text)
  "Locate RENDERED at END for the final filter INPUT and reply TEXT."
  (when (and end (eq (marker-buffer end) (current-buffer))
             (<= (point-min) end (point-max))
             (stringp text) (not (string-blank-p text))
             (stringp rendered) (not (string-blank-p rendered)))
    (save-excursion
      (save-match-data
        (goto-char end)
        (skip-chars-backward " \t\r\n")
        (let ((limit (point)) (case-fold-search nil))
          (when (emacsvox-ellama--match-reply (string-trim rendered))
            ;; Ellama can prepend separate reasoning and tool output.
            ;; Include only an answer we can separate from that prefix.
            (when (or (equal input (string-trim text))
                      (and (string-suffix-p (string-trim text) input)
                           (let ((beg (point)))
                             (goto-char limit)
                             (re-search-backward
                              (rx (or "</think>" "#+END_QUOTE")) beg t))
                           (goto-char (match-end 0))
                           (skip-chars-forward " \t\r\n" limit)))
              (when (< (point) limit)
                (cons (copy-marker (point) t) (copy-marker limit))))))))))

(declare-function emacsvox-frame-speech--origin "emacsvox-frame-speech" ())
(declare-function emacsvox-frame-speech-endpoint "emacsvox-frame-speech" (&optional frame))
(declare-function emacsvox-frame-speech--with-origin "emacsvox-frame-speech" (owner function &rest args))

(defun emacsvox-ellama--origin ()
  "Return the current request's speech connection or the desktop."
  (or (and (featurep 'emacsvox-frame-speech)
           (or (emacsvox-frame-speech--origin)
               (and (eq (current-buffer) (window-buffer))
                    (emacsvox-frame-speech-endpoint))))
      'desktop))

(defun emacsvox-ellama--callback (origin function &rest args)
  "Run FUNCTION with ARGS even if the speech connection ORIGIN expired."
  (if (featurep 'emacsvox-frame-speech)
      (apply #'emacsvox-frame-speech--with-origin origin function args)
    (apply function args)))

(defvar emacsvox-ellama--replacement nil
  "Buffer and bounds being replaced by the current request.")

(defun emacsvox-ellama--words (beg end visit)
  "Call VISIT for each word or punctuation mark from BEG to END.
Distinguish repeated words by their order within the selection."
  (save-match-data
    (save-excursion
      (goto-char beg)
      (let ((counts (make-hash-table :test #'equal)))
        (while (re-search-forward "[[:alnum:]_]+\\|[^ \t\r\n]" end t)
          (let ((word (downcase (match-string-no-properties 0))))
            (funcall visit (cons word (cl-incf (gethash word counts 0)))
                     (match-beginning 0) (match-end 0))))))))

(defun emacsvox-ellama--edit-marks (beg end)
  "Record only words with explicit voices or speech protection from BEG to END."
  (when (or (text-property-not-all beg end 'personality nil)
            (emacsvox-aural--word-protection beg end))
    (let ((marks (make-hash-table :test #'equal)))
      (emacsvox-ellama--words
       beg end
       (lambda (key start limit)
         (let* ((word (buffer-substring-no-properties start limit))
                (copy (emacsvox--protect-typed-text word start limit)))
           (unless (eq word copy) (puthash key copy marks)))))
      (unless (zerop (hash-table-count marks)) marks))))

(defun emacsvox-ellama--last-fragment (marks key)
  "Find a marked prefix of the last, possibly incomplete word KEY in MARKS."
  (let ((word (car key)))
    (cl-loop for field being the hash-keys of marks using (hash-values copy)
             when (and (= (cdr field) (cdr key)) (< (length word) (length copy))
                       (string-prefix-p word (car field)))
             return (substring copy 0 (length word)))))

(defun emacsvox-ellama--protect-word (source start limit)
  "Keep speech marks from SOURCE on the matching word at START through LIMIT."
  (pcase-dolist (`(,from ,to ,props) (object-intervals source))
    (when-let* ((kind (plist-get props 'emacsvox-aural--password-source)))
      (emacsvox--protect-yanked-range (+ start from) (+ start to) kind t)))
  (emacsvox--restore-inserted-voices start limit source))

(defun emacsvox-ellama--reset-fragment (start limit before)
  "Return a function restoring BEFORE if our marks are still at START to LIMIT."
  (let ((marked (buffer-substring start limit))
        (tick (buffer-chars-modified-tick)))
    (lambda ()
      (when (and (= tick (buffer-chars-modified-tick))
                 (<= (point-min) start limit (point-max))
                 (equal-including-properties marked (buffer-substring start limit)))
        (with-silent-modifications
          (pcase-dolist (`(,from ,to ,props) (object-intervals before))
            (set-text-properties (+ start from) (+ start to) props)))))))

(defun emacsvox-ellama--protect-edit (marks beg end)
  "Restore MARKS between BEG and END and return a reset for the last word."
  (let (reset)
    (emacsvox-ellama--words
     beg end
     (lambda (key start limit)
       (when-let* ((source (or (gethash key marks)
                               (and (= limit end)
                                    (emacsvox-ellama--last-fragment marks key))))
                   ((= (length source) (- limit start))))
         (let ((before (and (= limit end) (buffer-substring start limit))))
           (emacsvox-ellama--protect-word source start limit)
           ;; A protected prefix can grow into a different word.  Undo
           ;; only our provisional properties before the next update.
           (when before
             (setq reset (emacsvox-ellama--reset-fragment start limit before)))))))
    reset))

(defun emacsvox-ellama--marked-inserter (original buffer position filter)
  "Keep marks on words retained by an Ellama edit in BUFFER at POSITION.
Run the inserter built by ORIGINAL with its normal FILTER.  A stream
can keep the first letters of a word and insert only the remaining
letters, so restore marks on the complete word after each update."
  (let* ((insert-text (funcall original buffer position filter))
         (range emacsvox-ellama--replacement)
         (target (and range (get-buffer buffer))))
    (if-let* (((and target position (eq target (car range))
                    (= position (nth 1 range))))
              (marks (with-current-buffer target
                       (emacsvox-ellama--edit-marks (nth 1 range) (nth 2 range)))))
        (with-current-buffer target
          (let ((beg (copy-marker position)) (end (copy-marker position t)) reset)
            (lambda (text)
              (when (and reset (buffer-live-p target))
                (with-current-buffer target (funcall reset)))
              (unwind-protect (funcall insert-text text)
                (when (buffer-live-p target)
                  (with-current-buffer target
                    (when (<= (point-min) beg end (point-max))
                      (setq reset (emacsvox-ellama--protect-edit marks beg end)))))))))
      insert-text)))

(defvar emacsvox-ellama--edit-ticks (make-hash-table :test #'eq :weakness 'key)
  "Last known edit in each interactive replacement.
Ellama passes the same filter and error callbacks to subsequent
requests.  Keep a shared buffer and tick for the lifetime of those
callbacks, without storing the selected text.")

(defun emacsvox-ellama--intervening-edit-p (state)
  "Return non-nil if something outside this request changed STATE's buffer."
  (and (cdr state) (buffer-live-p (car state))
       (/= (cdr state) (buffer-modified-tick (car state)))))

(defun emacsvox-ellama--inserter (original buffer position filter)
  "Count only this request's insertions in BUFFER at POSITION.
Wrap the inserter built by ORIGINAL with FILTER."
  (let ((insert-text (emacsvox-ellama--marked-inserter original buffer position filter))
        (state (gethash filter emacsvox-ellama--edit-ticks)))
    (if (not (and state (eq (car state) (get-buffer buffer))))
        insert-text
      (lambda (text)
        ;; Once we see an outside edit, later chunks must not hide it.
        (let ((ours (not (emacsvox-ellama--intervening-edit-p state))))
          (prog1 (funcall insert-text text)
            (when (and ours (buffer-live-p (car state)))
              (setcdr state (buffer-modified-tick (car state))))))))))

(defvar ellama-undo-on-error)

(defun emacsvox-ellama--error-handler (original buffer callback &rest args)
  "Protect later edits before Ellama rolls back a replacement in BUFFER.
Run the handler built by ORIGINAL with CALLBACK and ARGS unchanged."
  (let ((handler (apply original buffer callback args))
        (state (gethash callback emacsvox-ellama--edit-ticks)))
    (if (not (and state (eq (car state) (get-buffer buffer))))
        handler
      (lambda (&rest error-args)
        (if (emacsvox-ellama--intervening-edit-p state)
            (with-current-buffer buffer
              (let ((ellama-undo-on-error nil)) (apply handler error-args)))
          (apply handler error-args))))))

(defconst emacsvox-ellama--edit-commands
  '(ellama-change ellama-code-add ellama-code-complete ellama-code-edit
    ellama-code-improve ellama-complete ellama-generate-commit-message
    ellama-improve-conciseness ellama-improve-grammar ellama-improve-wording
    ellama-make-format ellama-make-list ellama-make-table ellama-proofread
    ellama-write)
  "Interactive commands which insert or replace text at the source.")

(defvar emacsvox-speak-messages)

(defun emacsvox-ellama--warn (text)
  "Show TEXT and give one warning on the request's speech connection."
  (let ((emacsvox-speak-messages nil))
    (message "%s" text))
  (emacsvox-icon 'warn-user)
  (tts-speak text))

(defun emacsvox-ellama--finish (done text before)
  "Run DONE on TEXT and confirm an edit that differs from the digest BEFORE."
  (prog1
      (if (eq done 'ellama-fix-parens)
          ;; Ellama deletes backwards from the first unmatched delimiter,
          ;; even outside the insertion.  Use the scan from check-parens
          ;; without moving point, pushing the mark or deleting any text.
          (condition-case nil
              (scan-sexps (point-min) (point-max))
            (scan-error
             (setq before nil)
             (emacsvox-ellama--warn "Unmatched bracket or quote. Completion kept for review")))
        (ellama--run-done-callback done text))
    (when-let* ((before)
                (range emacsvox-ellama--reply)
                ((consp range))
                (beg (car range)) (end (cdr range))
                ((eq (current-buffer) (marker-buffer beg)))
                ((and (<= (point-min) beg) (< beg end) (<= end (point-max))))
                ((not (equal before (secure-hash 'sha256
                                                 (buffer-substring-no-properties beg end))))))
      (emacsvox-icon 'task-done))))

(defvar ellama--change-group)
(defvar ellama--request-context)
(defvar emacsvox--secret-overlays)
(declare-function ellama--request-context-add-cancel-function "ext:ellama" (context function))
(declare-function emacsvox--refresh-overlay-secrets "emacsvox-advice" (start end &optional released))

(defun emacsvox-ellama--restore-selection (beg end at-end overlays)
  "Restore speech OVERLAYS and an AT-END selection from BEG to END after undo."
  (when (and at-end (= (point) beg) (eq (mark t) beg))
    (goto-char end))
  (pcase-dolist (`(,overlay ,start ,end ,token) overlays)
    (when (and (or (eq (overlay-buffer overlay) (current-buffer))
                   (and (not (overlay-buffer overlay)) (overlay-get overlay 'evaporate)))
               (<= (point-min) start end (point-max)))
      (move-overlay overlay start end)
      (when token (emacsvox--refresh-overlay-secrets start end token)))))

(defun emacsvox-ellama--replace (original origin before prompt &rest args)
  "Run ORIGINAL on PROMPT and ARGS and recover an unanswered replacement.
Use Ellama's undo record for the deletion alone.  BEFORE identifies the
original selection when Ellama has already restored it.  Warn on ORIGIN."
  (pcase-let* ((`(,buffer ,beg ,end) emacsvox-ellama--replacement)
               (done (plist-get args :on-done))
               (failure (plist-get args :on-error))
               (overlays
                (cl-loop for ov in (overlays-in beg end)
                         when (or (overlay-get ov 'secret)
                                  (emacsvox-aural-voice-inaudible-p (overlay-get ov 'personality)))
                         collect (list ov (overlay-start ov) (overlay-end ov)
                                       (alist-get ov (bound-and-true-p emacsvox--secret-overlays)))))
               (initial (bound-and-true-p ellama--change-group))
               (at-end (and (region-active-p) (= (point) end) (= (mark) beg))))
    (let ((state (cons buffer nil)) group undo tick started)
      (cl-labels
          ((deleted (start limit old)
             (when (and (not group) (= start limit beg) (= old (- end beg))
                        (eq buffer (current-buffer))
                        (bound-and-true-p ellama--change-group)
                        (not (eq initial ellama--change-group)))
               (setq group ellama--change-group undo buffer-undo-list
                     ;; A new privacy mark can matter even if the words are unchanged.
                     tick (buffer-modified-tick))
               (setcdr state tick)))
           (recover (&optional outcome)
             (when (and group (buffer-live-p buffer))
               (with-current-buffer buffer
                 (when (eq group (bound-and-true-p ellama--change-group))
                   (save-restriction
                     (widen)
                     (cond
                      ((= tick (buffer-modified-tick))
                       ;; Accepting the group disables undo again in temporary buffers.
                       (if (eq buffer-undo-list t)
                           (let ((buffer-undo-list undo)) (cancel-change-group group))
                         (cancel-change-group group))
                       (emacsvox-ellama--restore-selection beg end at-end overlays)
                       (emacsvox-ellama--callback
                        origin #'emacsvox-ellama--warn "No replacement. Original text restored"))
                      ;; Ellama can undo its own edit on a provider error.
                      ((and (eq outcome 'failed) (bound-and-true-p ellama-undo-on-error)
                            (<= end (point-max))
                            (equal before (secure-hash 'sha256
                                                       (buffer-substring-no-properties beg end))))
                       (emacsvox-ellama--restore-selection beg end at-end overlays))
                      ((and (not (eq outcome 'complete))
                            (emacsvox-ellama--intervening-edit-p state))
                       (emacsvox-ellama--callback
                        origin #'emacsvox-ellama--warn
                        "Later edits kept. Review the original selection"))))))
               (setq group nil undo nil overlays nil))))
        (unwind-protect
            (let ((after-change-functions (cons #'deleted after-change-functions))
                  (report (lambda (reason)
                            (recover 'failed)
                            (if failure (funcall failure reason)
                              (error "Error calling the LLM: %s" reason)))))
              (puthash (plist-get args :filter) state emacsvox-ellama--edit-ticks)
              (puthash report state emacsvox-ellama--edit-ticks)
              (prog1
                  (apply original prompt
                         :on-done (lambda (text)
                                    (recover (and (not (string-empty-p (or text ""))) 'complete))
                                    (funcall done text))
                         :on-error report
                         args)
                (setq started t)
                (when (and group (bound-and-true-p ellama--request-context)
                           (fboundp 'ellama--request-context-add-cancel-function))
                  (ellama--request-context-add-cancel-function
                   ellama--request-context #'recover))))
          (unless started (recover)))))))

(defun emacsvox-ellama--stream (original prompt &rest args)
  "Track the speech connection and displayed reply for PROMPT and ARGS."
  (let* ((origin (emacsvox-ellama--origin))
         (failure (plist-get args :on-error))
         (buffer (get-buffer (or (plist-get args :buffer) (current-buffer))))
         (emacsvox-ellama--replacement
          (when-let* ((beg (plist-get args :replace-beg))
                      (end (plist-get args :replace-end))
                      ((and buffer
                            (with-current-buffer buffer (<= (point-min) beg end (point-max))))))
            (list buffer beg end)))
         (before
          (when (and (eq buffer (current-buffer))
                     (memq ems--interactive-fn-name emacsvox-ellama--edit-commands))
            ;; Do not keep an extra copy of the original draft in a callback.
            (secure-hash 'sha256
                         (if emacsvox-ellama--replacement
                             (apply #'buffer-substring-no-properties
                                    (cdr emacsvox-ellama--replacement))
                           "")))))
    (when failure
      (setq args (cons :on-error
                       (cons (lambda (message)
                               (emacsvox-ellama--callback origin failure message))
                             args))))
    (if-let* ((done (or (plist-get args :on-done) (and before #'ignore)))
              ((fboundp 'ellama--run-done-callback))
              (filter (or (plist-get args :filter)
                          (and (fboundp 'ellama--default-stream-filter)
                               (ellama--default-stream-filter
                                (or (plist-get args :buffer) (current-buffer)))))))
        (let ((run (if (and before emacsvox-ellama--replacement
                            (< (nth 1 emacsvox-ellama--replacement)
                               (nth 2 emacsvox-ellama--replacement)))
                       (apply-partially #'emacsvox-ellama--replace original origin before)
                     original))
              end input rendered)
          (apply run prompt
                 :filter (lambda (value)
                           ;; The filter runs at the insertion point for each
                           ;; update.  It may have side effects, so run it once.
                           (setq end (copy-marker (point) t)
                                 input value
                                 rendered (funcall filter value)))
                 :on-done (lambda (text)
                            (let ((emacsvox-ellama--reply
                                   (or (emacsvox-ellama--reply-bounds
                                        end input rendered text)
                                       'empty)))
                              (emacsvox-ellama--callback
                               origin #'emacsvox-ellama--finish done text before)))
                 args))
      (apply original prompt args))))

(defun emacsvox--advice-ellama-chat-done-after (text &rest _)
  "Read the displayed answer, using TEXT for standalone callbacks."
  (let* ((reply emacsvox-ellama--reply)
         (buffer (if (consp reply) (marker-buffer (car reply)) (current-buffer))))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (when-let* ((answer
                     (cond ((null reply) text)
                           ((and (consp reply)
                                 (<= (point-min) (car reply) (cdr reply) (point-max)))
                            (emacsvox-aural-source-substring (car reply) (cdr reply)))))
                    ((stringp answer))
                    ((not (string-blank-p answer))))
          (emacsvox-icon 'item)
          (tts-speak answer))))))

(defconst emacsvox-ellama--request-targets
  '(
   ellama-ask-about
   ellama-ask-line
   ellama-ask-selection
   ellama-change
   ellama-chat
   ellama-code-add
   ellama-code-complete
   ellama-code-edit
   ellama-code-improve
   ellama-code-review
   ellama-complete
   ellama-define-word
   ellama-improve-conciseness
   ellama-improve-grammar
   ellama-improve-wording
   ellama-make-format
   ellama-make-list
   ellama-make-table
   ellama-summarize
   ellama-summarize-webpage
   ellama-translate)
  "Current Ellama commands that submit an LLM request.")

(defconst emacsvox-ellama--other-submissions
  '(ellama-chat-send-last-message ellama-chat-with-system-from-buffer
    ellama-translate-buffer ellama-summarize-killring ellama-proofread
    ellama-write ellama-generate-commit-message ellama-plan-and-act
    ellama-ask-image ellama-chat-with-image ellama-chat-with-images
    ellama-ask-audio ellama-chat-with-audio ellama-chat-with-audios
    ellama-ask-audio-recording ellama-chat-with-audio-recording)
  "Additional commands confirmed by Ellama's request registration.")

(defun emacsvox-ellama--submitted (request &rest _)
  "Confirm a registered REQUEST once for the interactive command."
  (let ((command ems--interactive-fn-name))
    (when (and request
               (or (memq command emacsvox-ellama--request-targets)
                   (memq command emacsvox-ellama--other-submissions)
                   (and (eq command 'org-ctrl-c-ctrl-c)
                        (bound-and-true-p ellama--current-session)
                        (memq 'ellama-chat-send-last-message
                              (bound-and-true-p org-ctrl-c-ctrl-c-hook))))
               (ems-interactive-p command))
      (emacsvox-icon 'select-object)
      (tts-speak "Calling LLM"))))

;; Older releases have no request registration callback.
(cl-loop
 for target in emacsvox-ellama--request-targets
 for advice-function =
 (intern (format "emacsvox--advice-%s-after" target))
 do
 (eval
  `(defun ,advice-function (&rest _)
     ,(format "Report the LLM request submitted by `%s'." target)
     (when (and (not (fboundp 'ellama--set-current-request))
                (eq ems--interactive-fn-name ',target))
       (emacsvox-ellama--submitted t)))))

(defconst emacsvox-ellama--removed-targets
  '(ellama-add-code ellama-ask ellama-ask-interactive
    ellama-change-code ellama-complete-code ellama-enhance-code
    ellama-enhance-grammar-spelling ellama-enhance-wording
    ellama-make-concise ellama-render)
  "Obsolete Ellama command names removed during migration.")

(defconst emacsvox-ellama--advice-targets
  (cons 'ellama-chat-done emacsvox-ellama--request-targets)
  "Current Ellama targets that receive native after advice.")

(defun emacsvox-ellama--summarize-webpage (original url)
  "Keep HTTP headers and raw HTML out of the clipboard while summarizing URL."
  (require 'url)
  (let* ((fetch (symbol-function 'url-retrieve-synchronously))
         response
         ;; Ellama uses two cuts to discard the original response around
         ;; the rendered page.  Leave unrelated cuts and selections alone.
         (discard (lambda (cut beg end &optional region)
                    (if (and (eq response (current-buffer)) (not region))
                        (delete-region beg end)
                      (funcall cut beg end region)))))
    (unwind-protect
        (cl-letf (((symbol-function 'url-retrieve-synchronously)
                   (lambda (address &rest args)
                     (let ((buffer (apply fetch address args)))
                       (when (and (equal url address) (not response) (bufferp buffer))
                         (setq response buffer)
                         (advice-add 'kill-region :around discard))
                       buffer))))
          (funcall original url))
      (when response (advice-remove 'kill-region discard)))))

(defun emacsvox-ellama--install-advice ()
  "Install native advice after the optional Ellama package loads."
  (when (and (fboundp 'ellama--insert)
             (not (advice-member-p #'emacsvox-ellama--inserter 'ellama--insert)))
    (advice-add 'ellama--insert :around #'emacsvox-ellama--inserter))
  (when (and (fboundp 'ellama--error-handler)
             (not (advice-member-p #'emacsvox-ellama--error-handler 'ellama--error-handler)))
    (advice-add 'ellama--error-handler :around #'emacsvox-ellama--error-handler))
  (when (and (fboundp 'ellama-summarize-webpage)
             (not (advice-member-p #'emacsvox-ellama--summarize-webpage
                                   'ellama-summarize-webpage)))
    (advice-add 'ellama-summarize-webpage :around
                #'emacsvox-ellama--summarize-webpage))
  (when (and (fboundp 'ellama-stream)
             (not (advice-member-p #'emacsvox-ellama--stream 'ellama-stream)))
    (advice-add 'ellama-stream :around #'emacsvox-ellama--stream))
  (when (and (fboundp 'ellama--set-current-request)
             (not (advice-member-p #'emacsvox-ellama--submitted
                                   'ellama--set-current-request)))
    (advice-add 'ellama--set-current-request :after #'emacsvox-ellama--submitted))
  (dolist (target emacsvox-ellama--advice-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (when (and (fboundp target)
                 (not (advice-member-p function target)))
        (advice-add target :after function '((name . emacsvox)))))))

(with-eval-after-load 'ellama
  (emacsvox-ellama--install-advice))

(provide 'emacsvox-ellama)

;;; emacsvox-ellama.el ends here

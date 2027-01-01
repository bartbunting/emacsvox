;;; emacsvox-agent-shell-render.el --- Interpret Agent Shell renderings  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Bart Bunting
;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Bart Bunting <bart@ursys.com.au>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox,  Audio Desktop agent-shell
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
;;
;; Internal renderer compatibility boundary for `emacsvox-agent-shell'.
;; Interpret strings, text properties, and optional current-buffer fragment
;; metadata without loading Agent Shell or installing speech, advice, or hooks.
;; The main integration owns context capture, customization, delivery, and
;; activation/cleanup.  Private helper names remain available through it.

;;; Code:

(require 'cl-lib)
(cl-declaim (optimize (safety 0) (speed 3)))
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'emacsvox-text-tree)

;;; Speech copies

(defun emacsvox-agent-shell--speech-copy-without-yank-handler (text)
  "Return TEXT prepared for speech without invoking a clipboard handler.
Current Agent Shell strips presentation properties through its buffer copy
filter.  Releases before 2026-08-31 instead attached `yank-handler' to rendered
Markdown.  Bypass that legacy handler so `tts-speak' retains faces and other
aural display properties while copying TEXT into its private scratch buffer."
  (if (and (stringp text)
           (> (length text) 0)
           (text-property-not-all 0 (length text) 'yank-handler nil text))
      (let ((copy (copy-sequence text)))
        (remove-text-properties 0 (length copy) '(yank-handler nil) copy)
        copy)
    text))


;;; Prompt and chat label properties

(defun emacsvox-agent-shell--face-spec-includes-p (spec face)
  "Return non-nil when face SPEC contains FACE."
  (cond
   ((eq spec face) t)
   ((consp spec)
    (or (emacsvox-agent-shell--face-spec-includes-p (car spec) face)
        (emacsvox-agent-shell--face-spec-includes-p (cdr spec) face)))
   (t nil)))

(defun emacsvox-agent-shell--prompt-face-spec-p (spec)
  "Return non-nil when face SPEC denotes an Agent Shell prompt."
  (or
   (emacsvox-agent-shell--face-spec-includes-p spec 'agent-shell-prompt)
   (emacsvox-agent-shell--face-spec-includes-p
    spec 'comint-highlight-prompt)))

(defun emacsvox-agent-shell--chat-label-rendering (rendered)
  "Return semantic label information from chat overlay RENDERED text.
The car is the first nonblank display line, preserving its properties.  The
cdr is non-nil when later nonblank content belongs to the same rendering, as
with Agent Shell's live input marker."
  (when (stringp rendered)
    ;; Agent Shell gives newline comment syntax, so POSIX `space' character
    ;; classes are not stable in its buffers.  Match display whitespace
    ;; explicitly to keep overlay parsing independent of the syntax table.
    (when-let* ((start (string-match "[^ \t\n\r]" rendered)))
      (let* ((length (length rendered))
             (line-end (or (string-match "[\n\r]" rendered start) length))
             (label (string-trim (substring rendered start line-end)))
             (trailing-p
              (and (< line-end length)
                   (string-match-p
                    "[^ \t\n\r]" rendered (1+ line-end)))))
        (unless (string-empty-p label)
          (cons label trailing-p))))))

(defun emacsvox-agent-shell--prompt-face-at-p (text position)
  "Return non-nil when TEXT at POSITION carries an agent-shell prompt face."
  (or
   (emacsvox-agent-shell--prompt-face-spec-p
    (get-text-property position 'face text))
   (emacsvox-agent-shell--prompt-face-spec-p
    (get-text-property position 'font-lock-face text))))

(defun emacsvox-agent-shell--without-leading-chat-prompt (text)
  "Return TEXT without a leading prompt replaced by a visible chat label."
  (let ((position 0)
        (length (length text)))
    (while (and (< position length)
                (memq (aref text position) '(?\s ?\t ?\n ?\r)))
      (setq position (1+ position)))
    (let ((prompt-start position))
      (while (and (< position length)
                  (or (emacsvox-agent-shell--prompt-face-at-p text position)
                      (get-text-property position 'agent-shell-steer-prefix text)))
        (setq position (next-property-change position text length)))
      (if (= position prompt-start)
          text
        (while (and (< position length)
                    (memq (aref text position) '(?\s ?\t ?\n ?\r)))
          (setq position (1+ position)))
        (substring text position)))))


;;; Status compatibility

;; Agent-shell exposes a customizable renderer but no semantic status text
;; property.  Keep this glyph/face compatibility adapter isolated here; the
;; rendered-plan fixture test detects upstream rendering drift.
(defconst emacsvox-agent-shell--status-icon-contexts
  '((?◔ agent-shell-pending pending)
    (?◔ agent-shell-warning in-progress)
    (?… agent-shell-pending pending)
    (?… agent-shell-warning in-progress)
    (?✓ agent-shell-success completed)
    (?✗ agent-shell-error failed))
  "Rendered icon, face, and semantic status triples used for speech.
Both current and legacy Agent Shell wait icons are recognized.")

(defun emacsvox-agent-shell--status-at (text position)
  "Return the semantic status represented at POSITION in TEXT."
  (let ((character (aref text position))
        (face (get-text-property position 'face text))
        (font-lock-face
         (get-text-property position 'font-lock-face text)))
    (cl-loop
     for (icon status-face status)
     in emacsvox-agent-shell--status-icon-contexts
     when (and (= character icon)
               (or
                (emacsvox-agent-shell--face-spec-includes-p
                 face status-face)
                (emacsvox-agent-shell--face-spec-includes-p
                 font-lock-face status-face)))
     return status)))


;;; Semantic fragment classification

(defun emacsvox-agent-shell--fragment-has-renderer-thought-face-p
    (qualified-id position &optional text)
  "Return non-nil when QUALIFIED-ID has renderer-owned thought styling.
POSITION identifies the fragment in the current buffer, or in TEXT when that
string is non-nil.  ACP content cannot manufacture these Emacs text properties."
  (let* ((object text)
         (minimum (if text 0 (point-min)))
         (maximum (if text (length text) (point-max))))
    (when (and (integer-or-marker-p position)
               (< position maximum)
               (equal
                qualified-id
                (map-elt
                 (get-text-property
                  position 'agent-shell-ui-state object)
                 :qualified-id)))
      (let* ((start
              (or
               (previous-single-property-change
                (min (1+ position) maximum)
                'agent-shell-ui-state object minimum)
               minimum))
             (end
              (or
               (next-single-property-change
                position 'agent-shell-ui-state object maximum)
               maximum))
             (cursor start)
             found)
        (while (and (< cursor end) (not found))
          (setq found
                (seq-some
                 (lambda (face)
                   (or
                    (emacsvox-agent-shell--face-spec-includes-p
                     (get-text-property cursor 'face object) face)
                    (emacsvox-agent-shell--face-spec-includes-p
                     (get-text-property cursor 'font-lock-face object) face)))
                 '(agent-shell-thought-body agent-shell-section-heading)))
          (setq cursor
                (min
                 (or (next-single-property-change
                      cursor 'face object end)
                     end)
                 (or (next-single-property-change
                      cursor 'font-lock-face object end)
                     end))))
        found))))

(defun emacsvox-agent-shell--semantic-block-type
    (qualified-id state &optional position text)
  "Classify QUALIFIED-ID and renderer STATE for navigation.
POSITION identifies the fragment in the current buffer, or in TEXT.  Agent
Shell currently exposes no public semantic type, so keep compatibility
inference isolated here and let renderer-owned group provenance beat IDs."
  (cond
   ;; Group headers and members are renderer-owned structure.  A provider can
   ;; choose a tool ID that resembles any reserved suffix, so grouped members
   ;; default to tools.  Thoughts are the one legitimate grouped content type;
   ;; accept those only when Agent Shell applied its own thought styling.
   ((eq (map-elt state :kind) 'group) 'activity-group)
   ((map-elt state :group-id)
    (if (and (stringp qualified-id)
             (string-match-p "agent_thought_chunk\\'" qualified-id)
             (emacsvox-agent-shell--fragment-has-renderer-thought-face-p
              qualified-id position text))
        'thought
      'tool-call))
   ((and (stringp qualified-id)
         (string-match-p "agent_message_chunk\\'" qualified-id))
    'agent-response)
   ((and (stringp qualified-id)
         (string-match-p "user_message_chunk\\'" qualified-id))
    'user-prompt)
   ((and (stringp qualified-id)
         (string-match-p "agent_thought_chunk\\'" qualified-id))
    'thought)
   ((and (stringp qualified-id)
         (string-match-p "permission-" qualified-id))
    'permission)
   ((and (stringp qualified-id)
         (string-match-p "-plan\\'" qualified-id))
    'plan)
   ((equal qualified-id "bootstrapping-failed") 'error)
   ((and (stringp qualified-id)
         (string-match-p
          "\\(?:failed-\\|Error\\|out-of-turn-acp-bug\\|[Uu]nhandled\\)"
          qualified-id))
    'error)
   (t 'other)))


;;; Decorative renderer controls

(defun emacsvox-agent-shell--thought-heading-start (text start end)
  "Return the semantic thought heading start in TEXT from START to END.
Agent Shell places its configurable thought-process icon before text carrying
the `agent-shell-section-heading' face.  Restrict this compatibility inference
to a semantic thought fragment so ordinary faced text is never suppressed."
  (let* ((state (get-text-property start 'agent-shell-ui-state text))
         (qualified-id (and state (map-elt state :qualified-id))))
    (when (eq (emacsvox-agent-shell--semantic-block-type
               qualified-id state start text)
              'thought)
      (let ((position start))
        (while
            (and
             (< position end)
             (not
              (or
               (emacsvox-agent-shell--face-spec-includes-p
                (get-text-property position 'face text)
                'agent-shell-section-heading)
               (emacsvox-agent-shell--face-spec-includes-p
                (get-text-property position 'font-lock-face text)
                'agent-shell-section-heading))))
          (setq
           position
           (min
            (or (next-single-property-change
                 position 'face text end)
                end)
            (or (next-single-property-change
                 position 'font-lock-face text end)
                end))))
        (and (< position end) position)))))

(defun emacsvox-agent-shell--previous-tree-number (start fragment)
  "Return the preceding tree number in FRAGMENT before this panel's START."
  (save-restriction
    ;; The Markdown renderer narrows to the newly streamed tail.
    (widen)
    (let* ((edge (if (and (> start (point-min))
                          (get-text-property (1- start) 'emacsvox-text-tree-id))
                     start
                   (previous-single-property-change start 'emacsvox-text-tree-id nil (point-min))))
           (id (and (> edge (point-min))
                    (get-text-property (1- edge) 'emacsvox-text-tree-id))))
      (if (and (consp id) (equal (car id) fragment)) (cadr id) 0))))

(defun emacsvox-agent-shell--mark-text-trees (&rest _)
  "Mark complete plain-text tree panels in the accessible rendered region.
The renderer supplies complete source-block bodies and their original fences.
Open fences, programming-language blocks and ambiguous bodies remain literal."
  (save-match-data
    (let ((position (point-min)))
      (while (< position (point-max))
        (let* ((end (next-single-property-change
                     position 'agent-shell-markdown-source-block-body nil (point-max)))
               (source (get-text-property position 'agent-shell-markdown-source)))
          (when (and (get-text-property position 'agent-shell-markdown-source-block-body)
                     (stringp source)
                     (string-match-p
                      "\\`[ \t]*\\(?:`\\{3,\\}\\|~\\{3,\\}\\)[ \t]*\\(?:text\\|plaintext\\)?[ \t]*\n"
                      source))
            (let ((fragment (map-elt (get-text-property position 'agent-shell-ui-state)
                                     :qualified-id))
                  number)
              (emacsvox-text-tree--mark-region
               position end
               (when fragment
                 (lambda (root)
                   (unless number
                     (setq number (emacsvox-agent-shell--previous-tree-number position fragment)))
                   (list fragment (cl-incf number)
                         (save-excursion
                           (goto-char root)
                           (buffer-substring-no-properties root (line-end-position)))))))))
          (setq position end))))))

(defun emacsvox-agent-shell--without-table-borders-for-speech (text)
  "Return TEXT with rendered table borders replaced by spacing.
Require table provenance and the border face, preserving literal characters
in cells, prose and source blocks.  Keep the source and cell properties intact."
  (let ((position 0)
        (end (length text))
        (table-present
         (text-property-not-all
          0 (length text) 'agent-shell-markdown-table-source nil text))
        changed parts)
    (while (and table-present (< position end))
      (let* ((next (next-property-change position text end))
             (border
              (and (get-text-property position 'agent-shell-markdown-table-source text)
                   (not (get-text-property
                         position 'agent-shell-markdown-source-block-body text))
                   (or (emacsvox-agent-shell--face-spec-includes-p
                        (get-text-property position 'face text)
                        'agent-shell-markdown-table-border)
                       (emacsvox-agent-shell--face-spec-includes-p
                        (get-text-property position 'font-lock-face text)
                        'agent-shell-markdown-table-border)))))
        (push (if border
                  (progn (setq changed t) " ")
                (substring text position next))
              parts)
        (setq position next)))
    (if changed (apply #'concat (nreverse parts)) text)))

(defconst emacsvox-agent-shell--diff-heading-regexp
  "╭─+╮\n│ \\([^\n]*\\) │\n╰─+╯"
  "Complete three-line filename box emitted by Agent Shell's diff renderer.")

(defun emacsvox-agent-shell--mark-diff-heading (text)
  "Mark generated diff heading TEXT for speech, preserving visible text.
This filter belongs only on `agent-shell--diff-box', not arbitrary output."
  (save-match-data
    (if (and (stringp text)
             (string-match
              (concat "\\`" emacsvox-agent-shell--diff-heading-regexp "\\'") text))
        (let ((copy (copy-sequence text))
              (start (match-beginning 1))
              (end (match-end 1)))
          (put-text-property 0 (length copy)
                             'emacsvox-agent-shell-diff-heading 'border copy)
          (put-text-property start end
                             'emacsvox-agent-shell-diff-heading 'label copy)
          copy)
      text)))

(defun emacsvox-agent-shell--mark-existing-diff-headings ()
  "Recognize existing filename boxes immediately before rendered diff hunks.
Require fragment body provenance and the renderer's frozen hunk property.
Code, Markdown source blocks and ordinary tool output remain unchanged."
  (save-excursion
    (save-match-data
      (goto-char (point-min))
      (while (re-search-forward
              (concat "^" emacsvox-agent-shell--diff-heading-regexp "\n\n@@ ") nil t)
        (let* ((start (match-beginning 0))
               (end (- (match-end 0) 5))
               (label-start (match-beginning 1))
               (label-end (match-end 1))
               (hunk (+ end 2))
               (state (get-text-property start 'agent-shell-ui-state)))
          (when (and state
                     (eq (get-text-property start 'agent-shell-ui-section) 'body)
                     (equal state (get-text-property hunk 'agent-shell-ui-state))
                     (get-text-property hunk 'agent-shell-markdown-frozen)
                     (not (text-property-not-all
                           start end 'agent-shell-markdown-frozen nil))
                     (not (text-property-not-all
                           start end 'agent-shell-markdown-source-block-body nil)))
            (with-silent-modifications
              (put-text-property start end 'emacsvox-agent-shell-diff-heading 'border)
              (put-text-property label-start label-end
                                 'emacsvox-agent-shell-diff-heading 'label))))))))

(defun emacsvox-agent-shell--diff-headings-for-speech (text)
  "Replace marked diff boxes in TEXT with spoken file headings."
  (if (not (text-property-not-all
            0 (length text) 'emacsvox-agent-shell-diff-heading nil text))
      text
    (let ((position 0) parts)
      (while (< position (length text))
        (let* ((kind (get-text-property
                      position 'emacsvox-agent-shell-diff-heading text))
               (next (next-single-property-change
                      position 'emacsvox-agent-shell-diff-heading text (length text))))
          (pcase kind
            ('border nil)
            ('label
             (let ((label (substring text position next)))
               (remove-text-properties 0 (length label)
                                       '(emacsvox-agent-shell-diff-heading nil) label)
               (push (concat "File: " label) parts)))
            (_ (push (substring text position next) parts)))
          (setq position next)))
      (apply #'concat (nreverse parts)))))

(defun emacsvox-agent-shell--without-usage-bars (text)
  "Keep the percentage in TEXT and omit its redundant Agent Shell meter.
Agent Shell 1.1.5 renders eight cells in a usage fragment or the echo
area.  Keep literal bars in answers, tool output and editable input."
  (let ((position 0) (kept 0) parts)
    (save-match-data
      (while (string-match (rx digit "% " (group (+ (any "█░")))) text position)
        (setq position (match-end 0))
        (let* ((start (match-beginning 1))
               (state (get-text-property start 'agent-shell-ui-state text))
               (id (map-elt state :qualified-id)))
          (when (and (= (- position start) 8)
                     (memq (or (get-text-property start 'face text)
                               (get-text-property start 'font-lock-face text))
                           '(agent-shell-secondary agent-shell-warning agent-shell-error))
                     (if state
                         (and (stringp id)
                              (string-match-p (rx bos (+ digit) "-" (+ digit) "-usage" eos) id)
                              (not (map-elt state :group-id))
                              (not (eq (map-elt state :kind) 'group)))
                       (eq this-command 'agent-shell-show-usage)))
            (push (substring text kept (1- start)) parts)
            (setq kept position)))))
    (if parts (apply #'concat (nreverse (cons (substring text kept) parts))) text)))

(defun emacsvox-agent-shell--without-source-copy-buttons (text)
  "Remove marked copy buttons and their separating space from TEXT.
Keep literal occurrences of the same character in prose and code."
  (let ((property 'agent-shell-markdown-source-block-copy)
        (start 0)
        button parts)
    (while (setq button (text-property-not-all start (length text) property nil text))
      (let ((end (if (and (> button start) (eq (aref text (1- button)) ?\s))
                     (1- button)
                   button)))
        (push (substring text start end) parts))
      (setq start (next-single-property-change button property text (length text))))
    (if parts (apply #'concat (nreverse (cons (substring text start) parts))) text)))

(defun emacsvox-agent-shell--remove-visual-chrome-for-speech (text)
  "Return TEXT without Agent Shell's decorative fragment prefixes.
Remove property-scoped fold indicators from every fragment.  For semantic
thought fragments, also remove the configurable icon before the faced heading.
Rendered source-block copy controls are likewise omitted from continuous
speech; item navigation announces their action semantically.
Only the returned speech copy changes; pointwise character review still names
the original characters in the buffer."
  (setq text (emacsvox-agent-shell--without-usage-bars
              (emacsvox-text-tree--speech-text
               (emacsvox-agent-shell--diff-headings-for-speech
                (emacsvox-agent-shell--without-table-borders-for-speech text)))))
  (setq text (emacsvox-agent-shell--without-source-copy-buttons text))
  (let ((position 0)
        (length (length text))
        removals)
    (while (< position length)
      (let* ((section
              (get-text-property position 'agent-shell-ui-section text))
             (next
              (next-single-property-change
               position 'agent-shell-ui-section text length)))
        (pcase section
          ('indicator
           (push (cons position next) removals))
          ('label-left
           (when-let* ((heading
                        (emacsvox-agent-shell--thought-heading-start
                         text position next))
                       ((> heading position)))
             (push (cons position heading) removals))))
        (setq position next)))
    (if (null removals)
        text
      (let ((source-position 0)
            parts)
        (dolist (range (nreverse removals))
          (when (< source-position (car range))
            (push (substring text source-position (car range)) parts))
          (setq source-position (max source-position (cdr range))))
        (when (< source-position length)
          (push (substring text source-position) parts))
        (apply #'concat (nreverse parts))))))


;;; Answer body extraction

(defun emacsvox-agent-shell--string-section-range
    (text start end section)
  "Return SECTION's text-property range in TEXT between START and END."
  (let ((position start)
        result)
    (while (and (< position end) (not result))
      (let ((next
             (or (next-single-property-change
                  position 'agent-shell-ui-section text end)
                 end)))
        (when (eq (get-text-property
                   position 'agent-shell-ui-section text)
                  section)
          (setq result (cons position next)))
        (setq position next)))
    result))

(defun emacsvox-agent-shell--agent-answer-from-response (response &optional locate)
  "Return only rendered agent answer bodies from interaction RESPONSE.
Preserve their speech properties and order while excluding thoughts, plans,
tools, and other semantic fragments.  Use the complete text as a compatibility
fallback only when RESPONSE has no agent-shell semantic fragment properties.
If given, call LOCATE with each body offset and its trimmed text."
  (when (stringp response)
    (let ((position 0)
          ;; A restored exchange can include the live prompt and its draft.
          (end (or (text-property-any 0 (length response) 'field 'prompt response)
                   (length response)))
          semantic-p
          bodies)
      (while (< position end)
        (let* ((state
                (get-text-property
                 position 'agent-shell-ui-state response))
               (next
                (or (next-single-property-change
                     position 'agent-shell-ui-state response end)
                    end)))
          (when state
            (setq semantic-p t)
            (when
                (eq
                 (emacsvox-agent-shell--semantic-block-type
                  (map-elt state :qualified-id) state position response)
                 'agent-response)
              (when-let* ((body-range
                           (emacsvox-agent-shell--string-section-range
                            response position next 'body))
                          (body
                           (string-trim
                            (substring
                             response
                             (car body-range) (cdr body-range))))
                          ((not (string-empty-p body))))
                (when locate (funcall locate (car body-range) body))
                (push body bodies))))
          (setq position next)))
      (cond
       (bodies (string-join (nreverse bodies) "\n"))
       ((not semantic-p)
        (let ((plain (string-trim (substring response 0 end))))
          (unless (string-empty-p plain)
            (when locate (funcall locate 0 plain))
            plain)))))))

(provide 'emacsvox-agent-shell-render)
;;; emacsvox-agent-shell-render.el ends here

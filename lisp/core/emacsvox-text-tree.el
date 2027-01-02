;;; emacsvox-text-tree.el --- Recognize text trees for speech -*- lexical-binding: t; -*-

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
;; Shared, conservative interpretation of complete text trees.  Callers own
;; the decision that a region is eligible: this library installs no hooks,
;; reads no renderer properties and starts no speech.  Node offsets and depth
;; are retained independently of speech cleanup for later navigation adapters.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(defun emacsvox-text-tree--parse (text)
  "Return node plists for a complete tree or forest in TEXT, or nil.
Each node has zero-based :start, :label-start, :end and :depth entries.
Roots have depth zero.  Every root needs at least two branch lines.
Accept consistent Unicode or ASCII branches with fixed-width indentation.
Reject missing roots, depth jumps, mixed branch styles,
tab indentation and unrelated lines.
TEXT and its properties are never changed."
  (save-match-data
    (catch 'invalid
      (let ((offset 0) nodes root (count 0) (previous-depth 0) width style)
        (dolist (line (split-string text "\n"))
          (let ((end (+ offset (length line))))
            (cond
             ((string-match-p "\\` *\\'" line))
             ((string-match "\\`\\([ │|]*\\)\\([├└]─\\{1,2\\} \\|[|+`]--\\{1,2\\} \\)\\([^ \t].*\\)\\'" line)
              (let* ((indent (match-string 1 line))
                     (branch (match-string 2 line))
                     (label (match-beginning 3))
                     (unit (length branch))
                     (kind (if (memq (aref branch 0) '(?├ ?└)) 'unicode 'ascii))
                     (depth (1+ (/ (length indent) unit))))
                (unless (and root
                             (or (null width) (= width unit))
                             (or (null style) (eq style kind))
                             (zerop (% (length indent) unit))
                             (<= depth (1+ previous-depth))
                             (string-match-p
                              (concat "\\`\\(?:[ " (if (eq kind 'unicode) "│" "|")
                                      "]" (make-string (1- unit) ?\s) "\\)*\\'")
                              indent))
                  (throw 'invalid nil))
                (setq width unit style kind previous-depth depth count (1+ count))
                (push (list :start offset :label-start (+ offset label)
                            :end end :depth depth) nodes)))
             ((and (not (string-match-p "\\`[ \t│├└─|+`]" line))
                   (or (not root) (>= count 2)))
              (setq root t count 0 previous-depth 0 width nil style nil)
              (push (list :start offset :label-start offset :end end :depth 0) nodes))
             (t (throw 'invalid nil)))
            (setq offset (1+ end))))
        (when (and root (>= count 2)) (nreverse nodes))))))

(defun emacsvox-text-tree--parse-diagram (text)
  "Parse a vertical pipeline or branching diagram in one paragraph of TEXT.
Require at least one down arrow.  A vertical stroke may lead to an arrow
or a branch.  Every open fork must keep its vertical line through all the
intervening rows and end at a matching elbow.  Check those columns, not
the centring of each label.  Return nil for incomplete or ambiguous input."
  (when (string-match-p "^[ │|]*[▼↓⬇v] *$" text)
    (save-match-data
      (catch 'invalid
        ;; A single blank line can remain after splitting paragraphs.
        (let ((case-fold-search nil)
              (offset (if (string-match "\\` *\n" text) (match-end 0) 0))
              (index 0) nodes forks stem arrow previous has-flow has-branch width)
          (dolist (raw (split-string (string-trim-right (substring text offset) "\n *") "\n"))
            (let* ((line (string-trim-right raw " +"))
                   (end (+ offset (length raw)))
                   (rails (or (plist-get (car forks) :rails) ""))
                   (indent (substring line 0 (string-match "[^ │|]" line)))
                   (body (substring line (length indent)))
                   (label (length indent)) edge parent group)
              (when (or (string-empty-p line) (string-match-p "\t" line))
                (throw 'invalid nil))
              (cond
               ((string-empty-p body)
                (unless (and previous (not arrow) (or (not stem) (equal stem line)))
                  (throw 'invalid nil))
                (setq stem line))
               ((member body '("▼" "↓" "⬇" "v"))
                (unless (and previous (not arrow)
                             (string-prefix-p rails indent)
                             (string-blank-p (substring indent (length rails)))
                             (or (and (not stem) (not (equal body "v")))
                                 (equal stem (concat indent "│"))
                                 (equal stem (concat indent "|"))))
                  (throw 'invalid nil))
                (setq arrow t stem nil))
               ((string-match "\\`\\([├└]─\\{1,2\\} \\)[^ ]" body)
                (let* ((unit (length (match-string 1 body)))
                       (sibling (equal indent (plist-get (car forks) :indent))))
                  (unless (and previous (not arrow) (or (not width) (= width unit))
                               (or (not stem) (equal stem (concat indent "│")))
                               (or sibling
                                   (and (string-prefix-p rails indent)
                                        (string-blank-p (substring indent (length rails)))
                                        (>= label (plist-get previous :column)))))
                    (throw 'invalid nil))
                  (unless sibling
                    (push (list :indent indent :rails (concat indent "│")
                                :parent previous :group (list :size 0)) forks))
                  (setq group (plist-get (car forks) :group)
                        parent (plist-get (car forks) :parent)
                        width unit label (+ label unit) edge 'branch has-branch t)
                  (cl-incf (plist-get group :size))
                  (when (eq (aref body 0) ?└) (pop forks))))
               ((and (not stem) (or (not previous) arrow)
                     (string-prefix-p rails indent)
                     (string-blank-p (substring indent (length rails)))
                     (not (string-match-p "\\`[├└─+`▼↓⬇▲↑]" body)))
                (when previous
                  (setq parent previous edge 'flow has-flow t)))
               (t (throw 'invalid nil)))
              (when (or edge (not previous))
                (let* ((info (list :index index :edge edge
                                   :parent (plist-get parent :index)
                                   :group group :number (plist-get group :size)))
                       (depth (if parent (1+ (plist-get parent :depth)) 0)))
                  (when (and group (> (plist-get previous :depth) depth))
                    ;; A later overlay can hide or mute a label.  Keep only
                    ;; the index here and check the label when reading it.
                    (setq info (plist-put info :return (plist-get parent :index)))
                    (plist-put info :back-under (plist-get previous :parent)))
                  (push (list :start offset :label-start (+ offset label) :end end
                              :depth depth :diagram info) nodes)
                  (setq previous (list :column label :depth depth :index index
                                       :parent (plist-get parent :index))
                        index (1+ index) stem nil arrow nil)))
              (setq offset (1+ end))))
          (when (and has-flow (not forks) (not stem) (not arrow))
            (dolist (node nodes)
              (let ((info (plist-get node :diagram)))
                (plist-put info :kind (if has-branch 'diagram 'pipeline))
                (plist-put info :count index)))
            (nreverse nodes)))))))

(defun emacsvox-text-tree--parse-paragraphs (text &optional diagrams)
  "Return tree nodes from complete blank-separated paragraphs in TEXT.
An ambiguous paragraph remains literal in its entirety.  Separate prose
before or after a tree does not invalidate that tree.  Offsets refer to TEXT.
With DIAGRAMS, also recognise connected stages in rendered text panels."
  (save-match-data
    (let ((start 0) nodes)
      (while (< start (length text))
        (let* ((separator (string-match "\n[ ]*\n" text start))
               (end (or separator (length text)))
               (next (if separator (match-end 0) end)))
          (let ((paragraph (substring text start end)))
            (dolist (node (or (and diagrams (emacsvox-text-tree--parse-diagram paragraph))
                              (emacsvox-text-tree--parse paragraph)))
              (dolist (key '(:start :label-start :end))
                (plist-put node key (+ start (plist-get node key))))
              (push node nodes)))
          (setq start next)))
      (nreverse nodes))))

(defun emacsvox-text-tree--mark-region (start end &optional root-identity)
  "Mark complete trees and diagrams from START to END without changing text.
Return parsed nodes, or nil if no paragraph is recognised.
Replace previous annotations, including when recognition fails.
Keep depth on labels and prefixes, so copies and line speech retain context.
Callers supply a complete eligible region.  Optional ROOT-IDENTITY maps a
root position to its persistent identity within the host document."
  ;; Return cues can name a preceding label.  Keep sensitive text out of them.
  (let ((nodes (emacsvox-text-tree--parse-paragraphs
                (buffer-substring-no-properties start end)
                (not (seq-some (lambda (property)
                                 (text-property-not-all start end property nil))
                               '(secret emacsvox--overlay-secret
                                 emacsvox-aural--password-source)))))
        identity previous-end)
    (dolist (node nodes)
      (when (zerop (plist-get node :depth))
        (let* ((root (+ start (plist-get node :start)))
               (old (get-text-property root 'emacsvox-text-tree-id))
               (new (and root-identity (funcall root-identity root))))
          (setq identity (cond ((and new (not (equal new old))) new)
                               (old old)
                               (t (make-symbol "text-tree"))))))
      (plist-put node :tree-id identity))
    (with-silent-modifications
      (remove-text-properties start end
                              '(emacsvox-text-tree-depth nil
                                emacsvox-text-tree-id nil
                                emacsvox-text-tree-diagram nil
                                emacsvox-text-tree-prefix nil))
      (dolist (node nodes)
        (let ((begin (+ start (plist-get node :start)))
              (label (+ start (plist-get node :label-start)))
              (finish (+ start (plist-get node :end))))
          (put-text-property begin (min end (1+ finish)) 'emacsvox-text-tree-id
                             (plist-get node :tree-id))
          (put-text-property begin finish 'emacsvox-text-tree-depth
                             (plist-get node :depth))
          (when-let* ((info (plist-get node :diagram)))
            (put-text-property begin finish 'emacsvox-text-tree-diagram info)
            (when (and (plist-get info :parent) (< previous-end begin))
              (put-text-property previous-end begin 'emacsvox-text-tree-id
                                 (plist-get node :tree-id))
              (put-text-property previous-end begin 'emacsvox-text-tree-prefix 'connector)))
          (setq previous-end (1+ finish))
          (when (< begin label)
            (put-text-property begin label 'emacsvox-text-tree-prefix t)))))
    nodes))

(defun emacsvox-text-tree--speech-text (text)
  "Return TEXT with confirmed tree prefixes omitted from a speech copy.
Preserve label properties, depth and newlines.  Unmarked text is unchanged;
recognition belongs to the caller that has the complete source region."
  (if (not (text-property-not-all
            0 (length text) 'emacsvox-text-tree-prefix nil text))
      text
    (let ((position 0) parts)
      (while (< position (length text))
        (let ((next (next-single-property-change
                     position 'emacsvox-text-tree-prefix text (length text))))
          (unless (get-text-property position 'emacsvox-text-tree-prefix text)
            (push (substring text position next) parts))
          (setq position next)))
      (apply #'concat (nreverse parts)))))

(defun emacsvox-text-tree--indicator (event text &optional depth)
  "Return TEXT annotated as tree feedback EVENT at optional DEPTH.
Only the indicator carries these semantic facts; item labels remain separate.
The presentation layer can change its speech, voice, sound or tone without
changing the label.  This helper constructs data without loading speech."
  ;; A native submission otherwise gathers every sound at the beginning
  ;; of the response and merges repeated cues for the same transition.
  (propertize text
              'emacsvox-aural-object event
              'emacsvox-aural-facts
              (append (list :role 'tree-indicator :events (list event))
                      (when depth (list :tree-depth depth))
                      (when (and (eq event 'tree-level-changed) (natnump depth))
                        ;; Three semitones per level, bounded to three octaves.
                        (list :tree-tone-pitch (* 220.0 (expt 2.0 (/ (min depth 12) 4.0))))))))

(defun emacsvox-text-tree--exit (context)
  "Describe leaving the tree or diagram in CONTEXT."
  (emacsvox-text-tree--indicator
   'tree-exited
   (pcase (and (consp (cdr context)) (plist-get (cdr context) :kind))
     ('pipeline "End of pipeline. ")
     ('diagram "End of diagram. ")
     (_ "End of tree. "))))

(defun emacsvox-text-tree--branch-label (start end &optional text)
  "Return a short public label between START and END in TEXT or the buffer."
  (let ((pos start))
    (while (and (< pos end)
                (not (if text (get-text-property pos 'invisible text) (invisible-p pos)))
                (not (eq (get-char-property pos 'personality text) 'inaudible))
                (not (seq-some
                      (lambda (key) (get-char-property pos key text))
                      '(secret emacsvox--overlay-secret emacsvox-aural--password-source
                        emacsvox-aural-source-invisible emacsvox-aural--folded))))
      (setq pos (if text (next-property-change pos text end)
                  (next-char-property-change pos end))))
    (when (and (= pos end) (< start end))
      (let ((name (string-trim-right
                   (if text (substring-no-properties text start end)
                     (buffer-substring-no-properties start end)))))
        (when (<= 1 (length name) 80) name)))))

(defun emacsvox-text-tree--earlier-branch (id index)
  "Find a visible branch at INDEX in diagram ID during single-line review."
  (save-excursion
    (beginning-of-line)
    (while (and (not (bobp))
                (equal id (get-text-property (point) 'emacsvox-text-tree-id))
                (not (eql index (plist-get (get-text-property
                                            (point) 'emacsvox-text-tree-diagram) :index))))
      (forward-line -1))
    (when (and (equal id (get-text-property (point) 'emacsvox-text-tree-id))
               (eql index (plist-get (get-text-property (point) 'emacsvox-text-tree-diagram)
                                     :index)))
      (let ((start (if (get-text-property (point) 'emacsvox-text-tree-prefix)
                       (next-single-property-change
                        (point) 'emacsvox-text-tree-prefix nil (pos-eol))
                     (point))))
        (emacsvox-text-tree--branch-label start (pos-eol))))))

(defun emacsvox-text-tree--diagram-step (node previous &optional label)
  "Describe the transition to NODE from PREVIOUS in the same diagram.
LABEL retrieves the public name of a branch by index.
Use the arrow direction only when following an actual edge.  A wrapped
label or a split speech span can visit the same node more than once."
  (let ((index (plist-get node :index))
        (from (plist-get previous :index))
        (size (plist-get (plist-get node :group) :size)))
    (unless (equal index from)
      (concat
       (cond
        ((not from)
         (emacsvox-text-tree--indicator
          'tree-entered
          (cond ((eq (plist-get node :kind) 'diagram) "Diagram. ")
                ((zerop index) (format "Pipeline, %d stages. " (plist-get node :count)))
                (t (format "Pipeline. Stage %d of %d. " (1+ index) (plist-get node :count))))))
        ((eql index (plist-get previous :parent))
         (emacsvox-text-tree--indicator 'diagram-returned "Back to "))
        ((and (eq (plist-get node :edge) 'flow) (eql from (plist-get node :parent)))
         (emacsvox-text-tree--indicator 'diagram-flow "Flows to "))
        ((and (= from (1+ index)) (plist-get previous :back-under))
         (emacsvox-text-tree--indicator
          'diagram-returned
          (format "Back under %s. "
                  (or (and label (funcall label (plist-get previous :back-under)))
                      "the branch point"))))
        ((and (= index (1+ from)) (plist-get node :return))
         (emacsvox-text-tree--indicator
          'diagram-returned
          (format "Returning to %s. "
                  (or (and label (funcall label (plist-get node :return)))
                      "the branch point")))))
       (when (and size (not (eql index (plist-get previous :parent))))
         (emacsvox-text-tree--indicator
          'diagram-branch
          (if (= size 1) "Under it, "
            (format "Branch %d of %d. " (plist-get node :number) size))))))))

(defun emacsvox-text-tree--describe (text &optional previous)
  "Return (SPEECH . CONTEXT) for tree TEXT following PREVIOUS context.
Announce entry, exit and changed depths, omitting branch prefixes.  CONTEXT
pairs tree identity with depth or a diagram node.  It is nil outside.
Keep it for line navigation and start independent reading at nil.
Indicators carry separate semantic facts for presentation customization.
This function has no state and leaves TEXT and its properties unchanged."
  (if (not (text-property-not-all
            0 (length text) 'emacsvox-text-tree-id nil text))
      (cons (if previous
                (concat (emacsvox-text-tree--exit previous) text)
              text) nil)
    (let* ((clean (emacsvox-text-tree--speech-text text))
           (position 0) (context previous) labels parts)
      (while (< position (length clean))
        (let* ((id (get-text-property position 'emacsvox-text-tree-id clean))
               (depth (get-text-property position 'emacsvox-text-tree-depth clean))
               (next (min (next-single-property-change
                           position 'emacsvox-text-tree-id clean (length clean))
                          (next-single-property-change
                           position 'emacsvox-text-tree-depth clean (length clean))))
               (span (substring clean position next)))
          (cond
           ((and id (integerp depth))
            (unless (equal id (car context))
              (when context (push (emacsvox-text-tree--exit context) parts))
              (setq context nil labels nil))
            (if-let* ((node (get-text-property position 'emacsvox-text-tree-diagram clean)))
                (progn
                  ;; During continuous reading the parent may be in the
                  ;; speech copy, away from point.  Keep offsets local to it.
                  (unless labels (setq labels (make-hash-table :test #'eql)))
                  (puthash (plist-get node :index) (cons position next) labels)
                  (push (emacsvox-text-tree--diagram-step
                         node (and (consp (cdr context)) (cdr context))
                         (lambda (index)
                           (if-let* ((range (gethash index labels)))
                               (emacsvox-text-tree--branch-label (car range) (cdr range) clean)
                             (emacsvox-text-tree--earlier-branch id index))))
                        parts)
                  (setq context (cons id node)))
              (unless context
                (push (emacsvox-text-tree--indicator 'tree-entered "Tree. " depth) parts))
              (when (and (not (eql depth (cdr context))) (or (> depth 0) context))
                (push (emacsvox-text-tree--indicator
                       'tree-level-changed
                       (if (zerop depth) "Root. " (format "Level %d. " depth)) depth) parts))
              (setq context (cons id depth))))
           ;; A hidden span or spoken mask can interrupt the properties
           ;; of one drawing without taking the reader out of it.
           ((and context (not id)
                 (not (and (< next (length clean))
                           (equal (car context)
                                  (get-text-property next 'emacsvox-text-tree-id clean)))))
            (when (and (consp (cdr context)) (> position 0)
                       (not (eq (aref clean (1- position)) ?\n)))
              (push "\n" parts))
            (push (emacsvox-text-tree--exit context) parts)
            (setq context nil)))
          (push span parts)
          (setq position next)))
      (cons (apply #'concat (nreverse parts)) context))))

(defvar-local emacsvox-text-tree--document-bounds nil
  "Function returning the eligible document body at point as (START . END).")

(defvar-local emacsvox-text-tree--document-cache nil
  "Last parsed body as (revision start end nodes), indexed by source line.")

(defvar-local emacsvox-text-tree--document-context nil
  "Tree identity and depth from the last document line read.")

(defun emacsvox-text-tree--fence-body (start close)
  "Return the body of a plain-text fence opening at START and ending at CLOSE.
CLOSE is the beginning of the closing delimiter line."
  (save-excursion
    (goto-char start)
    (when (looking-at "[ ]*\\(`\\{3,\\}\\|~\\{3,\\}\\)[ \t]*\\(?:text\\|plaintext\\)?[ \t]*$")
      (let* ((fence (match-string-no-properties 1))
             (closing (concat "^[ ]*" (regexp-quote fence)
                              (regexp-quote (substring fence 0 1)) "*[ \t]*$"))
             (body (line-beginning-position 2))
             (limit (save-excursion (goto-char close) (pos-eol))))
        (goto-char body)
        (when (and (< body close) (re-search-forward closing limit t)
                   (= (match-beginning 0) close))
          (cons body close))))))

(defun emacsvox-text-tree--paragraph-bounds ()
  "Return the current blank-separated paragraph in a plain text buffer."
  (let ((start (save-excursion
                 (if (re-search-backward "^[ \t]*$" nil t)
                     (line-beginning-position 2) (point-min))))
        (end (save-excursion
               (if (re-search-forward "^[ \t]*$" nil t)
                   (line-beginning-position) (point-max)))))
    (cons start end)))

(defun emacsvox-text-tree--document-nodes (start end)
  "Index recognised nodes between START and END by source line beginning."
  (let ((index (make-hash-table :test #'eql)) root)
    (dolist (node (emacsvox-text-tree--parse-paragraphs
                   (buffer-substring-no-properties start end)))
      (let ((line (+ start (plist-get node :start)))
            (depth (plist-get node :depth)))
        (when (zerop depth) (setq root line))
        (puthash line (list root depth (+ start (plist-get node :label-start))) index)))
    index))

(defconst emacsvox-text-tree--line-motions
  '(next-line previous-line next-logical-line previous-logical-line))

(defun emacsvox-text-tree--document-body (position)
  "Find or parse the eligible body containing source POSITION.
Cache only one body and leave the source untouched."
  (let ((tick (buffer-chars-modified-tick)))
    (save-excursion
      (save-restriction
        (widen)
        (goto-char position)
        (beginning-of-line)
        (unless (and (equal tick (car emacsvox-text-tree--document-cache))
                     (<= (nth 1 emacsvox-text-tree--document-cache) position)
                     (< position (nth 2 emacsvox-text-tree--document-cache)))
          (setq emacsvox-text-tree--document-cache nil)
          ;; Only branch lines and possible roots warrant a document lookup.
          (when (or (looking-at-p "[ │|]*[├└|+`][-─]")
                    (save-excursion
                      (and (zerop (forward-line 1))
                           (looking-at-p "[ │|]*[├└|+`][-─]"))))
            (when-let* ((bounds (funcall (or emacsvox-text-tree--document-bounds
                                             #'emacsvox-text-tree--paragraph-bounds)))
                        (start (car bounds))
                        (end (cdr bounds))
                        ((<= start position)) ((< position end)))
              (setq emacsvox-text-tree--document-cache
                    (list tick start end (emacsvox-text-tree--document-nodes start end))))))
        emacsvox-text-tree--document-cache))))

(defun emacsvox-text-tree--document-node (position)
  "Return the recognised node on the source line containing POSITION."
  (when (or emacsvox-text-tree--document-bounds (eq major-mode 'text-mode))
    (save-match-data
      (when-let* ((cache (emacsvox-text-tree--document-body position)))
        (gethash (save-excursion (goto-char position) (pos-bol)) (nth 3 cache))))))

(defun emacsvox-text-tree--document-line (text start end &optional ordinary)
  "Return tree feedback for TEXT read from START to END, or nil.
Use ORDINARY for the destination after leaving a tree.  Retain context for
successive line movements and preserve the source properties of each label."
  (when (or emacsvox-text-tree--document-bounds (eq major-mode 'text-mode))
    (save-match-data
      (let* ((node (emacsvox-text-tree--document-node start))
             (previous (and (memq this-command emacsvox-text-tree--line-motions)
                            (memq last-command emacsvox-text-tree--line-motions)
                            emacsvox-text-tree--document-context))
             (result
              (cond
               ((and node (= (- end start) (length text)))
                (let* ((prefix (max 0 (- (nth 2 node) start)))
                       ;; A screen row can contain only the branch drawing.
                       ;; Give its depth a span even before the label is visible.
                       (label (if (>= prefix (length text)) (string ?\s)
                                (substring text prefix))))
                  (add-text-properties 0 (length label)
                                       (list 'emacsvox-text-tree-id (car node)
                                             'emacsvox-text-tree-depth (nth 1 node)) label)
                  (emacsvox-text-tree--describe label previous)))
               (previous (emacsvox-text-tree--describe (or ordinary text) previous)))))
        (setq emacsvox-text-tree--document-context (cdr result))
        (car result)))))

(provide 'emacsvox-text-tree)
;;; emacsvox-text-tree.el ends here

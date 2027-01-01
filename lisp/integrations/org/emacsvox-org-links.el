;;; emacsvox-org-links.el --- Org link navigation and actions  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, org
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

;; Move through the visible labels of descriptive links and report link
;; operations.  The Org entry point sets the order of the movement advice
;; and registers the link types.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'emacsvox-preamble)
(require 'emacsvox-aural-source)
(require 'emacsvox-aural-transport)
(require 'emacsvox-org-presentation)
(require 'emacsvox-amark)
(require 'org)
(require 'org-element)

(defvar emacsvox-speak-messages)
(declare-function emacsvox-org-speak-line-semantically "emacsvox-org-outline")

;;; Navigation through descriptive links

(defun emacsvox-org--hidden-link-markup-p (pos)
  "Return non-nil when POS is hidden by descriptive link display."
  (and (eq (get-char-property pos 'invisible) 'org-link)
       (invisible-p pos)
       (not (get-char-property pos 'display))))

(defun emacsvox-org--cue-link-entry (from)
  "Play the button cue when motion from FROM enters a visible Org link."
  ;; Org assigns the same link property to its target and its label.
  (let ((link (get-text-property (point) 'htmlize-link)))
    (when (and link (not (invisible-p (point)))
               (not (eq link (get-text-property from 'htmlize-link))))
      (let ((emacsvox-aural-submission-facts '(:role org-link :events (focus-entered))))
        (emacsvox-aural-present-legacy-icon
         'button (emacsvox-aural-capture-context 'org 'navigation))))))

(defun emacsvox-org--skip-link-markup (backward)
  "Move out of hidden Org link markup in the direction given by BACKWARD."
  (when (emacsvox-org--hidden-link-markup-p (point))
    (if backward
        (let ((begin (previous-single-char-property-change
                      (1+ (point)) 'invisible nil (point-min))))
          (when (= begin (point-min))
            ;; The label is the first visible character in the buffer.
            (goto-char (next-single-char-property-change (point) 'invisible))
            (signal 'beginning-of-buffer nil))
          (goto-char (1- begin)))
      (goto-char (next-single-char-property-change (point) 'invisible)))))

(defun emacsvox-org--descriptive-motion-p (target)
  "Return non-nil for interactive TARGET with descriptive Org links.
Leave the interactive command marker for the standard movement reader."
  (and (eq ems--interactive-fn-name target)
       (derived-mode-p 'org-mode)
       org-link-descriptive))

(defun emacsvox-org--link-character (target move count)
  "Keep a single character step by TARGET on visible text.
Call MOVE with the original COUNT even when starting on a bracket."
  (if (and (emacsvox-org--descriptive-motion-p target)
           (= 1 (abs (or count 1))))
      (progn
        ;; Line navigation can leave point on the opening bracket.
        (emacsvox-org--skip-link-markup nil)
        (let ((start (point)))
          (prog1 (funcall move count)
            (emacsvox-org--skip-link-markup (< (point) start)))))
    (funcall move count)))

(defun emacsvox-org--next-word-markup ()
  "Return hidden link markup between point and the end of the next word."
  (let* ((end (save-excursion (forward-word 1) (point)))
         (pos (text-property-any (point) end 'invisible 'org-link)))
    (and pos (emacsvox-org--hidden-link-markup-p pos) pos)))

(defun emacsvox-org--word-move (move count)
  "Call MOVE for COUNT word steps, skipping hidden link targets."
  (let ((step (if (< count 0) -1 1))
        (remaining (abs count))
        (ems--interactive-fn-name nil)
        (result t))
    (while (and result (> remaining 0))
      (let ((start (point)))
        (setq result (funcall move step))
        (cond
         ((> (point) start)
          ;; Forward word feedback reads the next word from this destination.
          ;; Its source can start with punctuation or a newline before a link.
          (let (markup)
            (while (setq markup (emacsvox-org--next-word-markup))
              (goto-char (next-single-char-property-change markup 'invisible)))
            (skip-syntax-forward " ")))
         ((< (point) start)
          (while (and result (emacsvox-org--hidden-link-markup-p (point)))
            (goto-char (previous-single-char-property-change
                        (1+ (point)) 'invisible nil (point-min)))
            (setq result (backward-word 1)))
          (emacsvox-org--skip-link-markup nil)))
        (when (= (point) start) (setq result nil))
        (cl-decf remaining)))
    result))

(defun emacsvox-org--link-word (target move count)
  "Call MOVE for COUNT words, skipping hidden targets during interactive TARGET."
  (if (and (emacsvox-org--descriptive-motion-p target) (/= (or count 1) 0))
      (emacsvox-org--word-move move (or count 1))
    (funcall move count)))

(defun emacsvox-org--link-entry (target move count)
  "Cue entry into a link after TARGET calls MOVE with COUNT."
  (if (emacsvox-org--descriptive-motion-p target)
      (let ((from (point)))
        (prog1 (funcall move count)
          (emacsvox-org--cue-link-entry from)))
    (funcall move count)))

(defun emacsvox-org--link-at-point ()
  "Return the selected link as displayed, including a multiline label."
  (when (derived-mode-p 'org-mode)
    (save-match-data
      (when-let* ((link (org-element-lineage (org-element-context) 'link t))
                  (start (org-element-property :begin link))
                  (end (- (org-element-property :end link)
                          (or (org-element-property :post-blank link) 0)))
                  ((<= start (point) (1- end))))
        ;; Point normally lands on hidden markup.  The parsed description
        ;; is available even when font lock has yet to hide the address.
        (when (and org-link-descriptive (org-element-property :contents-begin link))
          (setq start (org-element-property :contents-begin link)
                end (org-element-property :contents-end link)))
        (when (and (< start (point-max)) (> end (point-min)))
          (emacsvox-aural-source-substring (max start (point-min)) (min end (point-max))))))))

(defun emacsvox-org--move-link (target original arguments)
  "Read the link reached by TARGET via ORIGINAL and ARGUMENTS."
  (if (not (ems-interactive-p target))
      (apply original arguments)
    (let* ((start (point))
           (emacsvox-speak-messages nil)
           (result (apply original arguments))
           (emacsvox-aural-submission-delivery-policy 'replaceable)
           (emacsvox-aural-submission-interruption-policy 'lane))
      ;; Org returns t at a link, including after wrapping back to the
      ;; only link.  A miss returns the message and restores point.
      (if (not (eq result t))
          (emacsvox-aural-submit
           "No further link found" :module 'org :occasion 'navigation
           :facts '(:role org-link :events (operation-failed)))
        (emacsvox-org--submit-text
         (concat (if (or (eq target 'org-previous-link) (car arguments))
                     (when (>= (point) start) "Wrapped to end. ")
                   (when (<= (point) start) "Wrapped to beginning. "))
                 (or (emacsvox-org--link-at-point) (emacsvox-org--line-content)))
         (emacsvox-org--feedback-facts 'org-link 'focus-entered 'structure-navigation)
         'navigation 'large-movement))
      result)))

(defun emacsvox-org--save-mark (target original arguments)
  "Read the return key after TARGET saves a mark via ORIGINAL and ARGUMENTS."
  (if (not (ems-interactive-p target))
      (apply original arguments)
    (let* ((emacsvox-speak-messages nil)
           (result (apply original arguments)))
      (emacsvox-org--submit-text
       (or result "Position saved to mark ring")
       (emacsvox-org--feedback-facts 'org-content 'state-changed nil)
       'state-change 'mark-object)
      result)))

(defun emacsvox-org--return-to-mark (target original arguments)
  "Read the saved position TARGET reaches via ORIGINAL and ARGUMENTS."
  (if (not (ems-interactive-p target))
      (apply original arguments)
    (let* ((count (or (car arguments) 1))
           (repeated (eq last-command this-command))
           ;; Org 9.7 and 9.8 only use the prefix on repeat.  Start at
           ;; the requested entry without rotating the saved ring.
           (org-mark-ring (if (or repeated (<= count 1)) org-mark-ring
                            (nthcdr (1- count) org-mark-ring)))
           (entry (if repeated
                      (nthcdr count (or org-mark-ring-last-goto org-mark-ring))
                    org-mark-ring))
           (mark (car entry)))
      (unless (marker-buffer mark)
        ;; Keep Org's ring traversal and error, but avoid displaying an
        ;; unrelated buffer when the target of the jump would be nil.
        (setq org-mark-ring-last-goto entry)
        (error "Marker does not point anywhere"))
      ;; Jumping to an inaccessible mark silently stops at the nearer
      ;; boundary.  Check before Org switches buffers or unfolds a heading.
      (unless (with-current-buffer (marker-buffer mark)
                (<= (point-min) (marker-position mark) (point-max)))
        (setq org-mark-ring-last-goto entry)
        (user-error "Saved Org position is outside the narrowed section"))
      (prog1 (apply original arguments)
        (let ((emacsvox-aural-submission-delivery-policy 'replaceable)
              (emacsvox-aural-submission-interruption-policy 'lane))
          (if-let* ((link (emacsvox-org--link-at-point)))
              (emacsvox-org--submit-text
               link (emacsvox-org--feedback-facts 'org-link 'focus-entered 'structure-navigation)
               'navigation 'large-movement)
            (emacsvox-org-speak-line-semantically
             'navigation 'focus-entered 'structure-navigation 'large-movement)))))))

(defun emacsvox-org--link-display (target)
  "Announce the link display selected by TARGET without reading a URL."
  (when (ems-interactive-p target)
    (let ((emacsvox-aural-submission-delivery-policy 'replaceable)
          (emacsvox-aural-submission-interruption-policy 'lane))
      (emacsvox-org--submit-text
       (if org-link-descriptive "Descriptive links" "Literal links")
       (emacsvox-org--feedback-facts 'org-content 'state-changed 'display-changed)
       'state-change 'button))))

;;; Opening, inserting and storing links

(defun emacsvox--advice-org-open-at-point-around
    (original &rest arguments)
  "Open an Org link with destination content and one transition cue.

When a link selects another Org buffer, read its destination.
Other integrations supply their own content.  Org confirms a buffer
change with one `open-object' cue."
  (if (not (eq ems--interactive-fn-name 'org-open-at-point))
      (apply original arguments)
    (let ((source-buffer (current-buffer))
          (source-point (point))
          (prior-message (current-message))
          (emacsvox-speak-messages nil))
      (prog1
          (apply original arguments)
        (let ((facts
               (emacsvox-org--feedback-facts
                'org-link 'focus-entered 'link-opened)))
          (if (not (eq source-buffer (current-buffer)))
              (emacsvox-org--submit-text
               (when (and (derived-mode-p 'org-mode)
                          (eq (current-buffer) (window-buffer)))
                 (font-lock-ensure (line-beginning-position) (line-end-position))
                 (emacsvox-org--line-content))
               facts 'navigation 'open-object)
            (let ((message
                   (emacsvox-org--new-current-message prior-message)))
              (cond
               ((/= source-point (point))
                (emacsvox-org--submit-text
                 (emacsvox-org--line-content)
                 facts 'navigation 'large-movement))
               (message
                (emacsvox-org--submit-text
                 message facts 'notification 'open-object))))))))))

(defun emacsvox-org--insert-link (target original arguments)
  "Read the line where TARGET inserts a link using ORIGINAL with ARGUMENTS."
  (if (not (eq ems--interactive-fn-name target))
      (apply original arguments)
    (let ((emacsvox-speak-messages nil))
      (prog1
          ;; Org uses the interactive call to request a description.
          (apply #'funcall-interactively original arguments)
        (emacsvox-org--submit-text
         (emacsvox-org--line-content)
         (emacsvox-org--feedback-facts
          'org-link 'object-changed 'link-inserted)
         'edit 'mark-object)))))

(defun emacsvox--advice-org-store-link-around
    (original &rest arguments)
  "Store an interactive Org link quietly and present its description."
  (if (not (eq ems--interactive-fn-name 'org-store-link))
      (apply original arguments)
    (let ((prior-message (current-message))
          (emacsvox-speak-messages nil))
      (prog1
          (apply original arguments)
        (emacsvox-org--present-message-result
         'org-link 'state-changed 'link-stored prior-message
         "Org link stored" 'state-change 'mark-object)))))

(defun emacsvox-org--preview-link (target original arguments)
  "Report a change in link preview after TARGET calls ORIGINAL with ARGUMENTS."
  (emacsvox-org--change-with-message
   target original arguments 'org-link 'link-previewed 'button
   "Org link preview changed"))

;;; Audio marks

(defun org-amark-store-link ()
  "Store a link to a AMark.
Is enabled in the AMark Browser and M-Player Interaction buffers."
  (when-let*
      ((m (memq major-mode '(emacsvox-m-player-mode emacsvox-amark-mode)))
       (amark
        (if  (button-at (point))
            (button-get (button-at (point)) 'mark)
          (call-interactively #'emacsvox-amark-find)))
       (link
        (concat
         "amark:" (emacsvox-amark-path amark)
         "#" (emacsvox-amark-position amark))))
    (org-link-store-props
     :type "amark" :link link
     :description (emacsvox-amark-name amark) )
    link))

(defun org-amark-follow-link (name)
  "Follow an AMark link."
  (when-let*
      ((match (string-match "\\(.*\\)#\\(.*\\)" name))
       (filename (match-string 1 name))
       (position  (match-string 2 name)))
    (emacsvox-amark-play
     (make-emacsvox-amark :path filename  :position position))))

(defun emacsvox-org-amarks-play ()
  "Loop through and play list of Amarks from org buffer.
Hit C-g to break out of the loop.
Press `y' to play to next amark."
  (interactive)
  (org-element-map
   (org-element-parse-buffer)
   'link
   (lambda (link)
     (when (string= (org-element-property :type link) "amark")
       (org-amark-follow-link
        (org-element-property :path link))))))

;;; EWW marks

(defun org-ebook-store-link ()
  "Store a link to an EWW mark from an EBook. "
  (when-let*
      ((m (eq major-mode 'emacsvox-eww-marks-mode))
       (b (button-at (point)))
       (desc  (buffer-substring (button-start b) (button-end b)))
       (link
        (concat
         "ebook:" (button-label b))))
    (org-link-store-props
     :type "ebook" :link link :description desc )
    link))

;;; Media links

(declare-function
 emacsvox-eww-play-media-at-point "emacsvox-eww" (&optional playlist-p))

(declare-function empv-play "empv" (source))

(defsubst org--ems-yt-p (url)
  "Predicate to check for YT urls."
  (string-match
   (format
    "^%s"
    (regexp-opt
     '("https://www.youtube.com/"
       "https://youtube.com/"
       "https://youtu.be/"
       "https://yewtu.be/"
       "http://www.youtube.com/"
       "http://youtube.com/"
       "http://youtu.be/"
       "http://yewtu.be/")))
   url))

(defun emacsvox-org-e-media-follow-url (url)
  "Handle e-media URL, either mtv or mplayer based on URL."
  (cond
   ((org--ems-yt-p url) (empv-play url))
   (t (emacsvox-eww-play-media-at-point url))))

(provide 'emacsvox-org-links)

;;; emacsvox-org-links.el ends here

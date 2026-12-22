;;; emacsvox-terminal-completion-feedback.el --- Terminal completion feedback  -*- lexical-binding: t; -*-

;; Copyright (C) 1995 -- 2024, T. V. Raman
;; Copyright (c) 1994, 1995 by Digital Equipment Corporation.
;; Copyright (C) 2026 Emacsvox contributors
;; All Rights Reserved.
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: T. V. Raman <tv.raman.tv@gmail.com>
;; Maintainer: Emacsvox contributors
;; Keywords: Emacsvox, Audio Desktop, terminals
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

;; Announce an inline expansion or a bounded list.  Live and frozen review
;; describe the original rows even after a repeated Tab.

;;; Code:

(require 'emacsvox-terminal-submission)
(require 'emacsvox-terminal-output)

(defconst emacsvox-terminal--maximum-spoken-candidates 8
  "Maximum inferred terminal candidates spoken automatically at once.")

(defun emacsvox-terminal--present-inline-completion (text)
  "Present inline terminal completion TEXT as one semantic transaction."
  (when-let* ((content (emacsvox-terminal--bounded-output (list text))))
    (emacsvox-terminal--submit
     content '(:role candidate :events (completion-input-updated))
     'state-change)))

(defun emacsvox-terminal--completion-count-text (completion &optional view)
  "Describe the candidate or row count in COMPLETION.
VIEW is nil for automatic feedback, `review' for a live list or
`frozen' for a copy.  Only automatic feedback mentions a repeated Tab."
  (let* ((items-p (eq (plist-get completion :layout) 'items))
         (count (or (and items-p (plist-get completion :item-count))
                    (plist-get completion :row-count)
                    (length (plist-get completion :rows))))
         (visible (eq (plist-get completion :confidence) 'unanchored))
         (prefix (cond ((and (null view) (plist-get completion :repeated)) "Same ")
                       (visible "At least ")
                       (t "")))
         (amount (concat prefix (number-to-string count) (when visible " visible")))
         (noun (concat (if items-p "candidate" "completion row") (unless (= count 1) "s"))))
    (pcase view
      ('review (format "%s %s retained" amount noun))
      ('frozen (format "%s retained %s. " amount noun))
      (_ (format "%s %s" amount noun)))))

(defun emacsvox-terminal--bounded-completion-items (items)
  "Return bounded automatic speech for inferred candidate ITEMS."
  (let* ((total (length items))
         (shown-count (min total emacsvox-terminal--maximum-spoken-candidates))
         (text
          (emacsvox-terminal--bounded-output
           (emacsvox-terminal--list-slice items 0 shown-count))))
    (when (> total shown-count)
      (setq text
            (concat
             text "\n"
             (format "%d additional candidates not spoken"
                     (- total shown-count)))))
    text))

(defun emacsvox-terminal--present-completion-output (completion)
  "Present terminal candidate/help-row COMPLETION as one transaction."
  (let* ((count (emacsvox-terminal--completion-count-text completion))
         (body
          (unless (plist-get completion :repeated)
            (if (eq (plist-get completion :layout) 'items)
                (emacsvox-terminal--bounded-completion-items
                 (plist-get completion :items))
              (emacsvox-terminal--bounded-output
               (plist-get completion :rows)))))
         (content (if body (concat count "\n" body) count)))
    (unless (string-empty-p content)
      (emacsvox-terminal--submit content '(:role candidate :events (operation-completed))
               'state-change))))

(provide 'emacsvox-terminal-completion-feedback)
;;; emacsvox-terminal-completion-feedback.el ends here

;;; emacsvox-eat-lifecycle.el --- Follow applications across EAT redraws  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Emacsvox contributors
;; SPDX-License-Identifier: GPL-2.0-or-later

;; Author: Emacsvox contributors
;; Maintainer: Emacsvox contributors
;; Keywords: accessibility, terminals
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

;; Decide what can survive an application change from the supplied
;; observations. Keep inputs read-only. Activity dispatches the readers
;; and applies the decisions to the live terminal.

;;; Code:

(require 'emacsvox-eat-screen)

(defun emacsvox-eat--caller-matches-p (caller activity)
  "Whether CALLER can resume after ACTIVITY in the same area.
A missing window identity cannot stand in for a numbered window."
  (let ((source (plist-get caller :area))
        (target (plist-get activity :area)))
    (and source target
         (equal (plist-get source :window) (plist-get target :window))
         (emacsvox-eat--same-area-p source target))))

(defun emacsvox-eat--with-caller (activity caller)
  "Attach CALLER to a confirmed ACTIVITY in the same area.
Keep the input context alone, without the submission or old display."
  (when (emacsvox-eat--caller-matches-p caller activity)
    (plist-put (copy-sequence activity) :return-to caller)))

(defun emacsvox-eat--child-result (action result)
  "Keep the caller when ACTION confirms a child display in RESULT.
A submission starts in an input field. A launch already knows its
shell. Further navigation can inherit the original caller."
  (if-let* ((activity (plist-get result :activity))
            (caller (pcase (plist-get action :operation)
                      ('submit (plist-get action :before))
                      ('open (plist-get action :return-to))
                      (_ (let ((origin (plist-get action :origin)))
                           (plist-get (plist-get origin :activity) :return-to)))))
            (child (emacsvox-eat--with-caller activity caller)))
      (plist-put (copy-sequence result) :activity child)
    result))

(defun emacsvox-eat--continue-child (old new activity)
  "Carry a confirmed caller across a redraw of ACTIVITY from OLD to NEW."
  (let ((prior (plist-get old :activity)))
    (or (and (eq (plist-get prior :kind) (plist-get activity :kind))
             (equal (plist-get old :size) (plist-get new :size))
             (equal (plist-get old :generation) (plist-get new :generation))
             (emacsvox-eat--with-caller activity (plist-get prior :return-to)))
        activity)))

(defun emacsvox-eat--return-plan (screen)
  "Request confirmation of the caller when leaving the activity on SCREEN."
  (when-let* ((activity (plist-get screen :activity))
              (caller (plist-get activity :return-to))
              ((emacsvox-eat--caller-matches-p caller activity)))
    (list :before caller :origin screen :operation 'return :track t :timeout 'completion)))

(provide 'emacsvox-eat-lifecycle)
;;; emacsvox-eat-lifecycle.el ends here

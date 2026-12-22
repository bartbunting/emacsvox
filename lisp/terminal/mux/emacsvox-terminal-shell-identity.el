;;; emacsvox-terminal-shell-identity.el --- Match shells across layout changes  -*- lexical-binding: t; -*-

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

;; A pane rectangle or a window number is an address that can be reused.
;; Match a shell from completed rows on its redacted display.  The caller
;; owns the identities and decides how long to keep them.

;;; Code:

(require 'emacsvox-terminal-windows)
(require 'emacsvox-terminal-prompt)
(eval-when-compile (require 'cl-lib))

(defvar-local emacsvox-terminal--unzoomed-location nil
  "Last pane geometry before zoom, without terminal text or window titles.")

(defun emacsvox-terminal--shell-location (view outer)
  "Identify the active shell in VIEW using its enclosing windows in OUTER.
GNU Screen can show one window in several regions.  In tmux, each pane
of a window can have a different shell.  A zoomed pane needs evidence
of its original position in the same window."
  (when-let* (((plist-get view :cursor-row))
              ((or (not outer) (plist-get outer :cursor-row)))
              (path (emacsvox-terminal--window-locations view outer)))
    (when (seq-some (lambda (entry) (eq 'zoomed (nth 3 entry))) path)
      (setq path (when (equal (mapcar #'car path) (mapcar #'car emacsvox-terminal--unzoomed-location))
                   emacsvox-terminal--unzoomed-location)))
    (when (seq-every-p (lambda (entry) (emacsvox-terminal--identified-window-p (car entry))) path)
      (mapcar (lambda (entry)
                (let ((id (car entry)) (window (nth 1 entry)) (bounds (nth 2 entry)))
                  (if (or (eq 'screen (car id)) (equal bounds window)) id
                    (cons id bounds))))
              path))))

(cl-defstruct (emacsvox-terminal--shell-id (:constructor emacsvox-terminal--make-shell-id) (:copier nil))
  "A shell's last known address and evidence from its most recent reply.
JOINED holds the length and fingerprint of a reply ending on the prompt row."
  address trail joined)

(defun emacsvox-terminal--shell-trail (screen)
  "Fingerprint up to four completed rows above the cursor in SCREEN.
Keep the newest first.  Ignore terminal padding, the multiplexer
status, editing on the cursor row and empty submissions at a prompt."
  (when-let* ((row (plist-get screen :cursor-row))
              (area (emacsvox-terminal--application-area screen))
              (top (plist-get area :top))
              ((< top row (plist-get area :bottom))))
    (let* ((rows (plist-get screen :rows))
           (start (emacsvox-terminal--shell-input-start screen))
           (prompt (and start (string-trim-right (substring (nth row rows) 0 start))))
           trail)
      (cl-loop for line in (reverse (emacsvox-terminal--list-slice rows top row))
               for text = (string-trim-right (or line ""))
               while (< (length trail) 4)
               unless (or (string-empty-p text) (and (not trail) (equal text prompt)))
               do (push (secure-hash 'sha256 text nil nil t) trail))
      (nreverse trail))))

(defun emacsvox-terminal--joined-fingerprint (screen count)
  "Identify COUNT characters of a reply and prompt sharing a row in SCREEN.
Ignore any draft after the prompt.  Empty Return can leave the same
prefix as the final completed row, with its trailing padding removed."
  (when-let* ((count)
              (line (nth (plist-get screen :cursor-row) (plist-get screen :rows)))
              ((<= count (length line))))
    (secure-hash 'sha256 (string-trim-right (substring line 0 count)) nil nil t)))

(defun emacsvox-terminal--remember-shell (shell screen joined)
  "Keep the last confirmed rows of SHELL on SCREEN, excluding drafts.
JOINED is the length of a final line shared with the prompt, if any."
  (let ((prefix (emacsvox-terminal--joined-fingerprint screen joined)))
    (setf (emacsvox-terminal--shell-id-trail shell) (emacsvox-terminal--shell-trail screen)
          (emacsvox-terminal--shell-id-joined shell) (and prefix (cons joined prefix)))))

(defun emacsvox-terminal--shell-family (address)
  "Find the enclosing windows in which a shell at ADDRESS can move.
Only the innermost layer may change.  tmux trades panes in one
window.  GNU Screen can give the whole window another number."
  (let* ((last (car (last address)))
         (window (if (consp (car last)) (car last) last)))
    (cons (if (eq (car window) 'screen) 'screen window) (butlast address))))

(defun emacsvox-terminal--shell-matches-p (shell screen trail same current)
  "Check SHELL against SCREEN and TRAIL at the SAME or a new address.
Only the uninterrupted CURRENT shell can keep a blank display after
clear.  Shorter panes can lose old rows.  A match across positions
needs at least two completed rows and agreement on every shared row."
  (let ((prior (emacsvox-terminal--shell-id-trail shell))
        (joined (emacsvox-terminal--shell-id-joined shell)))
    (and (or (not joined)
             (equal (cdr joined) (emacsvox-terminal--joined-fingerprint screen (car joined)))
             ;; An empty Return puts the joined row above a fresh prompt.
             (and (equal (cdr joined) (car trail)) (pop trail)))
         (or (and same (or trail (eq shell current)) (equal trail prior))
             (and (cdr prior) (cdr trail)
                  (cl-loop for a in prior for b in trail always (equal a b)))))))

(defun emacsvox-terminal--shell-container (screen outer address)
  "Return the multiplexer display enclosing SCREEN at ADDRESS in OUTER.
Sibling panes use coordinates relative to the innermost window.
Verify the enclosing windows before looking for a previous location."
  (if (not (cdr address)) (or outer screen)
    (when-let* ((path (emacsvox-terminal--window-locations screen outer))
                ((length= path (length address))))
      (emacsvox-terminal--mux-inside outer (butlast path)))))

(defun emacsvox-terminal--previous-pane (outer pane)
  "Return the former PANE if still visible in its local display OUTER.
Verify the bounds against current dividers or numbered captions."
  (when-let* ((area (emacsvox-terminal--application-area outer))
              (window (list (plist-get area :top) 0 (plist-get area :bottom)
                            (car (plist-get outer :size))))
              (layer (catch 'uncertain
                       (if (eq (car pane) 'screen)
                           (when-let* ((regions (emacsvox-terminal--screen-regions outer area window))
                                       (region (cl-find pane regions :key #'cadr :test #'equal)))
                             (append (list 'screen pane) (car region)))
                         (when (member (cdr pane)
                                       (emacsvox-terminal--tmux-rectangles (plist-get outer :rows) window 0))
                           (cons 'tmux pane))))))
    (emacsvox-terminal--pane-screen outer layer 'document)))

(defun emacsvox-terminal--pane-shows-reply-p (previous trail)
  "Whether PREVIOUS still displays the last pair of rows from TRAIL.
The other pane can disprove a move.  Its rows never enter a result."
  (let (last)
    (cl-loop for line in (plist-get previous :rows)
             for text = (string-trim-right line)
             unless (string-empty-p text)
             thereis (let ((row (secure-hash 'sha256 text nil nil t)))
                       (prog1 (and (equal row (car trail)) (equal last (cadr trail)))
                         (setq last row))))))

(defun emacsvox-terminal--shell-relocated-p (shell address screen outer known)
  "Does SCREEN inside OUTER show SHELL moving to ADDRESS?
A numbered Screen window can exchange positions with a KNOWN window.
A tmux pane can change its bounds or displace an unrelated neighbour."
  (let* ((place (emacsvox-terminal--shell-id-address shell))
         (a (car (last place))) (b (car (last address))))
    (cond
     ((equal place address) t)
     ;; A split, a join or a resize preserves some of the previous area.
     ((and (not (eq (car a) 'screen))
           (or (not (consp (car a))) (not (consp (car b)))
               (and (< (max (nth 1 a) (nth 1 b)) (min (nth 3 a) (nth 3 b)))
                    (< (max (nth 2 a) (nth 2 b)) (min (nth 4 a) (nth 4 b)))))) t)
     (t (when-let* ((display (emacsvox-terminal--shell-container screen outer address)))
          (if-let* ((previous (emacsvox-terminal--previous-pane display a)))
              (not (emacsvox-terminal--pane-shows-reply-p
                    previous (emacsvox-terminal--shell-id-trail shell)))
            known))))))

(defun emacsvox-terminal--identify-shell (address screen outer locations current)
  "Find the unique owner of SCREEN at ADDRESS within OUTER.
LOCATIONS pairs each retained command's address with its shell.
CURRENT received the last command without an intervening change
of address.  Only that shell can still own an empty display after
clear.  Never merge histories on the strength of position alone."
  (let ((trail (emacsvox-terminal--shell-trail screen))
        (family (emacsvox-terminal--shell-family address))
        match)
    (catch 'identified
      ;; A confirmed zoom can leave only the prompt visible.
      (when (and current (not trail) (equal address (emacsvox-terminal--shell-id-address current))
                 emacsvox-terminal--unzoomed-location
                 (emacsvox-terminal--tmux-zoomed-p screen (emacsvox-terminal--application-area screen)))
        (throw 'identified current))
      (dolist (shell (seq-uniq (mapcar #'cdr locations) #'eq))
        (let* ((place (emacsvox-terminal--shell-id-address shell))
               (same (equal address place)))
          (when (and (or same (equal family (emacsvox-terminal--shell-family place)))
                     (emacsvox-terminal--shell-matches-p shell screen trail same current))
            (when (and same (eq shell current)) (throw 'identified shell))
            (when match (throw 'identified nil))
            (setq match shell))))
      ;; A previously unseen neighbour can run exactly the same command.
      ;; Follow a layout change or an exchange between known locations.
      (and match
           (emacsvox-terminal--shell-relocated-p match address screen outer (assoc address locations))
           match))))

(provide 'emacsvox-terminal-shell-identity)
;;; emacsvox-terminal-shell-identity.el ends here

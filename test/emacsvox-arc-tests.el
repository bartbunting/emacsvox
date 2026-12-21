;;; emacsvox-arc-tests.el --- Archive mode advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated Archive mode advice.

;;; Code:

(require 'ert)
(require 'emacsvox-test-speech)
(require 'arc-mode)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-arc.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(ert-deftest emacsvox-arc-inspection-keys-work-on-load ()
  "Check the inspection keys in a listing when the integration loads."
  (let ((archive-mode-map (copy-keymap archive-mode-map))
        (module (symbol-file 'emacsvox-arc-speak-file-size)))
    (with-temp-buffer
      (use-local-map archive-mode-map)
      (dolist (key '("z" "/" "c" "."))
        (define-key archive-mode-map key nil))
      (load module nil t t)
      (should (eq (key-binding "z") #'emacsvox-arc-speak-file-size))
      (should (eq (key-binding "/") #'emacsvox-arc-speak-file-permissions))
      (should (eq (key-binding "c") #'emacsvox-arc-speak-file-modification-time))
      (should (eq (key-binding ".") #'emacsvox-arc-speak-file-name)))))

(defconst emacsvox-test--arc-after-targets
  '(archive-next-line archive-previous-line)
  "Current Emacs 31 Archive mode targets using direct after advice.")

(ert-deftest emacsvox-arc-advice-is-directly-registered ()
  "Archive mode advice is attached directly to current Emacs 31 targets."
  (should (advice-member-p #'emacsvox--advice-archive-extract-around 'archive-extract))
  (should (advice-member-p #'emacsvox-arc--mark-around 'archive-flag-deleted))
  (should (advice-member-p #'emacsvox-arc--mark-around 'archive-unmark-all-files))
  (dolist (target emacsvox-test--arc-after-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (fboundp target))
      (should (fboundp function))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-arc-navigation-feedback-is-target-aware ()
  "Only the matching Archive navigation command speaks."
  (let ((ems--interactive-fn-name 'archive-previous-line)
        events)
    (cl-letf (((symbol-function 'emacsvox-archive-speak-line)
               (lambda () (push 'line events))))
      (emacsvox--advice-archive-next-line-after)
      (emacsvox--advice-archive-previous-line-after))
    (should (equal events '(line)))))

(ert-deftest emacsvox-arc-marking-feedback-is-target-aware ()
  "Track changed flags, the affected name, and the row actually reached."
  (with-temp-buffer
    (emacsvox-test--arc-listing "Blue" "Green" "Plums")
    (let ((emacsvox-speak-messages nil))
      (should-not (cadr (emacsvox-test--command-output (key-binding "d") 0)))
      (pcase-dolist (`(,key ,label ,icon ,event)
                     '(("m" "Marked Blue" "mark-object" entry-marked)
                       ("d" "Flagged for deletion Blue" "mark-object" entry-deletion-flagged)
                       ("u" "Unmarked Blue" "deselect-object" entry-unmarked)))
        (goto-char archive-file-list-start)
        (pcase-let* ((`(,wire ,plans . ,_) (emacsvox-test--command-output (key-binding key)))
                     (action (car plans))
                     (next (car (last plans))))
          (should (string-search (concat "/" icon ".") wire))
          (should (string-search label wire))
          (should (< (string-search label wire) (string-search "Green" wire)))
          (should (memq event (plist-get (emacsvox-aural-concrete-plan-facts action) :events)))
          (should (equal (emacsvox-aural-concrete-plan-object-id action)
                         (list 'arc 'position (marker-position archive-file-list-start))))
          (should (equal (emacsvox-aural-concrete-plan-object-id next)
                         (list 'arc 'position (line-beginning-position)))))
        (goto-char archive-file-list-start)
        (let ((wire (car (emacsvox-test--command-output (key-binding key)))))
          (should-not (string-search (concat "/" icon ".") wire))
          (should (string-search "Green" wire)))))))

(ert-deftest emacsvox-arc-counts-only-marks-that-change ()
  "Count actual edits and preserve Archive's negative counts and clear command."
  (with-temp-buffer
    (emacsvox-test--arc-listing "Blue" "Green" "Plums")
    (let ((emacsvox-speak-messages nil))
      (emacsvox-test--command-output (key-binding "m"))
      (goto-char archive-file-list-start)
      (let ((wire (car (emacsvox-test--command-output (key-binding "m") 3))))
        (should (string-search "Marked 2 files" wire))
        (should-not (string-search "/mark-object." wire (1+ (string-search "/mark-object." wire))))
        (should-not (string-search "3 files" wire)))
      (goto-char archive-file-list-start)
      (forward-line 1)
      (let ((wire (car (emacsvox-test--command-output (key-binding "u") -1))))
        (should (string-search "Unmarked Green" wire))
        (should (string-search "Blue" wire)))
      (let ((wire (car (emacsvox-test--command-output #'archive-unmark-all-files))))
        (should (string-search "Unmarked 2 files" wire))
        (should (string-search "/deselect-object." wire)))
      (should-not (cadr (emacsvox-test--command-output #'archive-unmark-all-files))))))

(ert-deftest emacsvox-arc-open-feedback-follows-the-selected-window ()
  "A failed extraction keeps its error.  A successful open keeps its cue."
  (skip-unless (and (display-graphic-p) (executable-find "zip") (executable-find "unzip")))
  (let* ((directory (make-temp-file "emacsvox-zip-" t))
         (default-directory (file-name-as-directory directory))
         (file (expand-file-name "Fruit.zip"))
         (member "Orchard.txt")
         (archive-zip-extract '("unzip" "-qq" "-c"))
         (emacsvox-speak-messages t)
         (last-input-event nil)
         archive opened)
    (unwind-protect
        (save-window-excursion
          (write-region "Apples" nil member nil 'silent)
          (should (zerop (call-process "zip" nil nil nil "-q" file member)))
          (switch-to-buffer (setq archive (find-file-noselect file)))
          (goto-char archive-file-list-start)
          (let ((archive-zip-extract '("absent-extractor-emacsvox")))
            (dolist (key '("RET" "o" "v"))
              (let ((wire (car (emacsvox-test--command-output (key-binding (kbd key))))))
                (should (eq archive (window-buffer)))
                (should-not (string-search "/open-object." wire))
                (should (string-search "absent-extractor-emacsvox" wire)))))
          (let ((archive-zip-extract '("false")))
            (dolist (key '("RET" "o" "v"))
              (let ((wire (car (emacsvox-test--command-output (key-binding (kbd key))))))
                (should (eq archive (window-buffer)))
                (should-not (get-buffer "Orchard.txt (Fruit.zip)"))
                (should-not (string-search "/open-object." wire))
                (should (string-search "Extraction failed" wire)))))
          (dolist (key '("RET" "o" "v"))
            (switch-to-buffer archive)
            (delete-other-windows)
            (let* ((wire (car (emacsvox-test--command-output (key-binding (kbd key)))))
                   (open (string-search "/open-object." wire)))
              (setq opened (window-buffer))
              (should-not (eq opened archive))
              (should (equal "Apples" (buffer-string)))
              (should open)
              (should (string-search member wire open))
              (should-not (string-search "/open-object." wire (1+ open)))
              (should-not (string-search "\ns\n" wire open)))))
      (dolist (buffer (list opened archive))
        (when (buffer-live-p buffer) (kill-buffer buffer)))
      (delete-directory directory t))))

(ert-deftest emacsvox-arc-failed-copy-keeps-the-destination ()
  "An extractor can fail with no data or after producing some bytes."
  (skip-unless (and (executable-find "zip") (executable-find "unzip")
                    (executable-find "sh")))
  (let* ((directory (make-temp-file "emacsvox-zip-copy-" t))
         (default-directory (file-name-as-directory directory))
         (archive (expand-file-name "Fruit.zip"))
         (destination (expand-file-name "saved.txt"))
         (read-file-name-function (lambda (&rest _) destination))
         (original "Existing file")
         (archive-zip-extract '("unzip" "-qq" "-c"))
         listing)
    (unwind-protect
        (save-window-excursion
          (write-region "Red" nil "Apple" nil 'silent)
          (write-region "" nil "Empty" nil 'silent)
          (write-region original nil destination nil 'silent)
          (should (zerop (call-process "zip" nil nil nil "-q" archive "Apple" "Empty")))
          (switch-to-buffer (setq listing (find-file-noselect archive)))
          (goto-char archive-file-list-start)
          (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
            (dolist (archive-zip-extract '(("absent-extractor-emacsvox")
                                           ("sh" "-c" "exit 1")
                                           ("sh" "-c" "printf incomplete && exit 2")))
              (should-error (emacsvox-test--command-output (key-binding "C"))
                            :type 'user-error)
              (should (equal original
                             (with-temp-buffer
                               (insert-file-contents-literally destination)
                               (buffer-string)))))
            (emacsvox-test--command-output (key-binding "C"))
            (should (equal "Red" (with-temp-buffer
                                   (insert-file-contents-literally destination)
                                   (buffer-string))))
            (archive-goto-file "Empty")
            (emacsvox-test--command-output (key-binding "C"))
            (should (zerop (file-attribute-size (file-attributes destination))))
            (let ((last-input-event nil))
              (emacsvox-test--command-output (key-binding (kbd "RET")))
              (should-not (eq listing (current-buffer)))
              (should (zerop (buffer-size)))
              (kill-buffer (current-buffer)))))
      (when (buffer-live-p listing) (kill-buffer listing))
      (delete-directory directory t))))

(ert-deftest emacsvox-arc-multiple-copies-stop-on-the-failed-member ()
  "Keep the first completed copy and leave the second destination alone."
  (skip-unless (and (executable-find "zip") (executable-find "sh")))
  (let* ((directory (make-temp-file "emacsvox-zip-many-" t))
         (default-directory (file-name-as-directory directory))
         (archive (expand-file-name "Fruit.zip"))
         (target (expand-file-name "copies/"))
         (archive-zip-extract '("sh" "-c" "test \"$1\" = Apple && printf Red"))
         listing)
    (unwind-protect
        (save-window-excursion
          (make-directory target)
          (write-region "Red" nil "Apple" nil 'silent)
          (write-region "Gold" nil "Pear" nil 'silent)
          (should (zerop (call-process "zip" nil nil nil "-q" archive "Apple" "Pear")))
          (switch-to-buffer (setq listing (find-file-noselect archive)))
          (should-error (funcall-interactively #'archive-copy-file '("Apple" "Pear") target)
                        :type 'user-error)
          (should (equal "Red" (with-temp-buffer
                                 (insert-file-contents-literally (expand-file-name "Apple" target))
                                 (buffer-string))))
          (should-not (file-exists-p (expand-file-name "Pear" target))))
      (when (buffer-live-p listing) (kill-buffer listing))
      (delete-directory directory t))))

(ert-deftest emacsvox-arc-reads-members-independently-of-visible-columns ()
  "Navigation and inspection keep the full member name and hidden metadata."
  (dolist (hidden '(nil (Mode Date&Time)))
    (with-temp-buffer
      (setq major-mode 'archive-mode)
      (let* ((archive-hidden-columns hidden)
             (name "two words.txt")
             (entry (archive--file-desc name name #o644 5 "4-Mar-2020 05:06:00"))
             (archive-files (archive--summarize-descs (list entry)))
             spoken)
        (goto-char archive-file-list-start)
        (cl-letf (((symbol-function 'emacsvox-aural-submit)
                   (lambda (text &rest _) (push text spoken))))
          (emacsvox-archive-speak-line)
          (emacsvox-arc-speak-file-name)
          (emacsvox-arc-speak-file-size)
          (emacsvox-arc-speak-file-modification-time)
          (emacsvox-arc-speak-file-permissions))
        (should (equal (nreverse spoken)
                       '("two words.txt" "File: two words.txt" "Size: 5"
                         "Modified on 4-Mar-2020 05:06:00"
                         "Permissions -rw-r--r--")))))))

(defun emacsvox-test--arc-listing (&rest names)
  "Set up an Archive listing in the current buffer with NAMES."
  (setq major-mode 'archive-mode)
  (use-local-map archive-mode-map)
  (setq-local archive-files
              (archive--summarize-descs
               (mapcar (lambda (name)
                         (archive--file-desc name name #o644 5 "4-Mar-2020 05:06:00"))
                       names)))
  (goto-char archive-file-list-start))

(ert-deftest emacsvox-arc-read-the-displayed-name-with-its-speech-marks ()
  "Compare motion and explicit inspection with the selected archive member."
  (dolist (kind '(secret overlay mute emphasis))
    (with-temp-buffer
      (let ((emacsvox-speak-messages nil)
            (archive-hidden-columns '(Mode Date&Time))
            (name "Red Citrus Pie"))
        (emacsvox-test--arc-listing "Apple" name)
        (setq-local voice-lock-mode t)
        (let* ((end (search-forward "Citrus"))
               (start (- end 6)))
          (pcase kind
            ('secret (put-text-property start end 'secret t))
            ('overlay (overlay-put (make-overlay start end) 'secret t))
            ('mute (put-text-property start end 'personality 'inaudible))
            ('emphasis (put-text-property start end 'personality 'voice-animate))))
        (goto-char archive-file-list-start)
        (dolist (key '("n" "."))
          (ert-info ((format "%s %s" kind key))
            (pcase-let* ((`(,wire ,plans ,history ,diagnostics)
                          (emacsvox-test--command-output (key-binding key)))
                         (runs (emacsvox-aural-presentation-record-runs (car (read history)))))
              (should (equal name (archive--file-desc-int-file-name (archive-get-descr))))
              (should (string-search "Red" wire))
              (should (string-search "Pie" wire))
              (when (memq kind '(secret overlay))
                (dolist (text (list history diagnostics))
                  (should-not (string-search "Citrus" text))))
              (if (eq kind 'mute)
                  (should-not (string-search "Citrus" wire))
                (should (string-search "Citrus" wire)))
              (when (eq kind 'emphasis)
                  (let ((run (cl-find "Citrus" runs :key #'cadr :test #'equal)))
                    (should run)
                    (should (eq 'animate
                                (emacsvox-aural-concrete-content-voice-request
                                 (emacsvox-aural-concrete-plan-content (car run)))))))
              (should plans)
              (dolist (plan plans)
                (should (equal (emacsvox-aural-concrete-plan-object-id plan)
                               (list 'arc 'position (line-beginning-position))))))))))))

(ert-deftest emacsvox-arc-revisit-marked-members ()
  "A member keeps its identity and state when revisited and inspected."
  (with-temp-buffer
    (let ((emacsvox-speak-messages nil))
      (emacsvox-test--arc-listing "Blue" "Green")
      (dolist (step '(("m" marked) ("d" deletion-flagged) ("u" nil)))
        (emacsvox-test--command-output (key-binding (car step)))
        (should (equal "Green" (archive--file-desc-int-file-name (archive-get-descr))))
        (dolist (key '("p" "z"))
          (pcase-let* ((`(,wire ,plans ,_ ,_)
                        (emacsvox-test--command-output (key-binding key)))
                       (plan (car plans))
                       (facts (emacsvox-aural-concrete-plan-facts plan)))
            (should (string-search (if (equal key "p") "Blue" "Size") wire))
            (should (equal (emacsvox-aural-concrete-plan-object-id plan)
                           (list 'arc 'position (marker-position archive-file-list-start))))
            (should (eq (plist-get facts :entry-kind) 'file))
            (should (equal (plist-get facts :states) (delq nil (list (cadr step)))))
            (if (equal key "p")
                (should (memq 'focus-entered (plist-get facts :events)))
              (should (memq 'entry-inspected (plist-get facts :events)))
              (should (eq (plist-get facts :entry-inspection-kind) 'size)))))))))

(provide 'emacsvox-arc-tests)
;;; emacsvox-arc-tests.el ends here

;;; emacsvox-typo-tests.el --- Typo advice tests -*- lexical-binding: t; -*-

;;; Code:
(require 'ert)
(require 'emacsvox-test-speech)
(require 'package)
(package-initialize)
(require 'typo)
(load (expand-file-name "../lisp/integrations/emacsvox-typo.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil nil)

(ert-deftest emacsvox-typo-advice-is-current-and-direct ()
  "Current Typo targets use native advice directly."
  (should (advice-member-p #'emacsvox-typo--cycle-around 'typo-insert-cycle))
  (dolist (target emacsvox-typo--advice-targets)
    (let ((function (intern (format "emacsvox--advice-%s-around" target))))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(defun emacsvox-test--typo (key initial &optional count quiet private repeat messages)
  "Type KEY after INITIAL in Typo mode and capture the edit and speech.
Use prefix COUNT, disable typing echo when QUIET and cover the edit
with a secret overlay when PRIVATE.  REPEAT supplies keys for cycling.
MESSAGES enables speech for Typo's own hints."
  (with-temp-buffer
    (text-mode)
    (typo-mode 1)
    (insert initial)
    (when private
      (overlay-put (make-overlay 1 (point) nil nil t) 'secret t))
    (let* ((typo-language "English")
           (emacsvox-character-echo (not quiet)) (emacsvox-word-echo nil)
           (emacsvox-speak-messages messages) (emacsvox-last-message nil)
           (last-command nil) (last-input-event key) (last-command-event key)
           (unread-command-events (append repeat '(97 7)))
           (result (emacsvox-test--command-output (key-binding (vector key)) count)))
      (cons (buffer-substring-no-properties 1 (point-max)) result))))

(ert-deftest emacsvox-typo-graphical-ordinary-echo ()
  "Self insertion already handles the key, including counts and a quiet keyboard."
  (skip-unless (display-graphic-p))
  (dolist (count '(nil 0 2))
    (dolist (quiet '(nil t))
      (let* ((out (emacsvox-test--typo ?. "Red" count quiet))
             (wire (cadr out)))
        (should (equal (car out) (concat "Red" (make-string (or count 1) ?.))))
        (if (or quiet (eq count 0))
            (if (eq count 0)
                (should (string-empty-p wire))
              (should-not (string-match-p "^[ql] " wire)))
          (should (= 2 (length (split-string wire "q {dot "))))))))
  (should (string-empty-p (cadr (emacsvox-test--typo ?. "Red." 0))))
  (should (string-empty-p (cadr (emacsvox-test--typo ?. "O" 0 nil t)))))

(ert-deftest emacsvox-typo-graphical-replacements-follow-character-echo ()
  "Read a transformed character once, respecting echo and password settings."
  (skip-unless (display-graphic-p))
  (let ((out (emacsvox-test--typo ?. "Red..")))
    (should (equal "Red…" (car out)))
    (should (string-search "horizontal ellipsis" (cadr out))))
  (should-not (string-match-p "^[ql] " (cadr (emacsvox-test--typo ?. "Red.." nil t))))
  (dolist (count '(nil 2))
    (let ((out (emacsvox-test--typo ?\" "O" count nil t)))
      (emacsvox-test--check-live-only (cdr out) "quot")
      (should (= 2 (length (split-string (cadr out) "quot")))))))

(ert-deftest emacsvox-typo-graphical-cycle-hint-and-review ()
  "Keep both parts of the visible hint out of retained feedback."
  (skip-unless (display-graphic-p))
  (let ((kill-ring nil) (kill-ring-yank-pointer nil)
        (interprogram-cut-function nil) (interprogram-paste-function nil)
        (message-log-max 400))
    (let ((out (emacsvox-test--typo ?- "O" nil nil nil "-" t)))
      (should (equal (car out) "O–"))
      (should (string-search "EN DASH" (cadr out)))
      (should-not (string-search "q {en dash " (cadr out))))
    (let ((out (emacsvox-test--typo ?- "O" nil nil t "-" t)))
      (should (equal (car out) "O–"))
      (emacsvox-test--check-live-only (cdr out) "EN DASH")
      (should-not (string-search "q {en dash " (cadr out)))
      (let ((review (emacsvox-test--command-output 'emacsvox-speak-message-again)))
        (emacsvox-test--check-live-only review "EN DASH")
        (should (string-search "EN DASH" (car kill-ring)))
        (should-not (string-search "EN DASH" (emacsvox-aural--replay-copy (car kill-ring))))))))

(provide 'emacsvox-typo-tests)
;;; emacsvox-typo-tests.el ends here

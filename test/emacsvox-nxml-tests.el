;;; emacsvox-nxml-tests.el --- NXML advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated NXML advice.

;;; Code:

(require 'ert)
(require 'nxml-mode)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-nxml.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(defconst emacsvox-test--nxml-after-targets
  '(nxml-insert-xml-declaration
    nxml-backward-up-element
    nxml-forward-balanced-item
    nxml-up-element
    nxml-forward-paragraph
    nxml-backward-paragraph
    nxml-forward-element
    nxml-backward-element
    nxml-balanced-close-start-tag-block
    nxml-finish-element
    nxml-balanced-close-start-tag-inline
    nxml-hide-all-text-content
    nxml-hide-direct-text-content
    nxml-hide-other
    nxml-hide-subheadings
    nxml-hide-text-content
    nxml-show
    nxml-show-all
    nxml-show-direct-subheadings
    nxml-show-direct-text-content
    nxml-show-subheadings)
  "Current Emacs 31 NXML targets using direct after advice.")

(ert-deftest emacsvox-nxml-advice-is-directly-registered ()
  "NXML advice is attached directly to current Emacs 31 commands."
  (dolist (target emacsvox-test--nxml-after-targets)
    (let ((function
           (intern (format "emacsvox--advice-%s-after" target))))
      (should (commandp target))
      (should (fboundp function))
      (should (advice-member-p function target))))
  (dolist
      (entry
       '((nxml-electric-slash
          emacsvox--advice-nxml-electric-slash-around)
         (nxml-complete emacsvox--advice-nxml-complete-around)))
    (pcase-let ((`(,target ,function) entry))
      (should (commandp target))
      (should (advice-member-p function target))))
  (should-not (commandp 'nxml-backward-single-paragraph))
  (should-not (commandp 'nxml-backward-single-balanced-item)))

(ert-deftest emacsvox-nxml-electric-slash-follows-the-edit ()
  "Read just the inserted text when nXML adds or removes indentation."
  (require 'emacsvox-test-speech)
  (dolist (case '(("<root>\n <pear>\n             <" nil "/pear>" t)
                  ("<root>\n        <pear>\n<" nil "/pear>" t)
                  ("<root><pear" nil "/>" t)
                  ("<root><pear>text" nil "/" nil)
                  ("<root><pear><" 2 "//" nil)
                  ("<root>" 0 "" nil)))
    (ert-info ((format "%S" case))
      (with-temp-buffer
        (nxml-mode)
        (setq-local nxml-slash-auto-complete-flag t)
        (insert (car case))
        (let* ((last-command-event ?/)
               (out (emacsvox-test--command-output (key-binding "/") (cadr case)))
               (wire (car out))
               (plans (cadr out)))
          (should (string-suffix-p (concat (string-trim-left
                                            (car (last (split-string (car case) "\n"))))
                                           (nth 2 case))
                                   (buffer-string)))
          (cond
           ((zerop (or (cadr case) 1))
            (should (equal (buffer-string) (car case)))
            (should-not plans))
           (t
            (should-not (string-search "root" wire))
            (should-not (string-search "text" wire))
            (when (string-search "pear" (nth 2 case))
              (should (< (string-search "/pear" wire) (string-search "/close-object." wire))))
            (should (eq (nth 3 case) (and (string-search "/close-object." wire) t)))
            (let* ((plan (car (last plans)))
                   (context (emacsvox-aural-concrete-plan-context plan)))
              (should (eq 'nxml (plist-get context :module)))
              (should (eq 'edit (plist-get context :occasion)))
              (should (memq 'object-changed
                            (plist-get (emacsvox-aural-concrete-plan-facts plan) :events)))))))))))

(ert-deftest emacsvox-nxml-completion-calls-original-once ()
  "Interactive NXML completion speaks the text from one original call."
  (with-temp-buffer
    (let ((ems--interactive-fn-name 'nxml-complete)
          (calls 0)
          events)
      (cl-letf (((symbol-function 'emacsvox-speak-region)
                 (lambda (start end)
                   (push (buffer-substring start end) events))))
        (should
         (eq
          'result
          (emacsvox--advice-nxml-complete-around
           (lambda ()
             (setq calls (1+ calls))
             (insert "element")
             'result)))))
      (should (= calls 1))
      (should (equal events '("element"))))))

(ert-deftest emacsvox-nxml-programmatic-completion-runs-once-quietly ()
  "Programmatic NXML completion invokes the original once without feedback."
  (let ((calls 0)
        events)
    (cl-letf (((symbol-function 'emacsvox-speak-region)
               (lambda (&rest arguments) (push arguments events))))
      (should
       (eq
        'result
        (emacsvox--advice-nxml-complete-around
         (lambda ()
           (setq calls (1+ calls))
           'result)))))
    (should (= calls 1))
    (should-not events)))

(ert-deftest emacsvox-nxml-navigation-feedback-is-target-aware ()
  "Only feedback for the matching NXML movement command is emitted."
  (let ((ems--interactive-fn-name 'nxml-forward-element)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-speak-line)
               (lambda () (push 'line events))))
      (emacsvox--advice-nxml-backward-element-after)
      (emacsvox--advice-nxml-forward-element-after))
    (should
     (equal
      (nreverse events)
      '((icon large-movement) line)))))

(ert-deftest emacsvox-nxml-close-feedback-names-element ()
  "The inserted end tag determines the confirmation, even beside another tag."
  (require 'emacsvox-test-speech)
  (dolist (command '(nxml-finish-element nxml-balanced-close-start-tag-inline
                     nxml-balanced-close-start-tag-block))
    (with-temp-buffer
      (nxml-mode)
      (insert "<root>\n  <fruit:pear")
      (when (eq command 'nxml-finish-element) (insert ">"))
      (save-excursion (insert "</root>"))
      (let* ((out (emacsvox-test--command-output command))
             (wire (car out))
             (plan (car (cadr out))))
        (should (string-search "</fruit:pear>" (buffer-string)))
        (should (string-search "Closed fruit:pear" wire))
        (should-not (string-search "root" wire))
        (should (< (string-search "/close-object." wire) (string-search "Closed" wire)))
        (should (eq 'nxml (plist-get (emacsvox-aural-concrete-plan-context plan) :module)))
        (should (memq 'object-changed
                      (plist-get (emacsvox-aural-concrete-plan-facts plan) :events)))))))

(ert-deftest emacsvox-nxml-generated-names-keep-speech-marks ()
  "Use only the corresponding opening name, including when splitting."
  (require 'emacsvox-test-speech)
  (dolist (case '((nxml-finish-element ">text")
                  (nxml-split-element ">text")
                  (nxml-electric-slash ">text<")
                  (nxml-balanced-close-start-tag-block "")
                  (nxml-balanced-close-start-tag-inline " role=\"test\"")))
    (ert-info ((format "%S" case))
      (with-temp-buffer
        (nxml-mode)
        (setq-local nxml-slash-auto-complete-flag t voice-lock-mode t)
        (insert "<fruit:pearjam>\n  <" (propertize "fruit" 'personality 'voice-animate)
                ":pear" (propertize "jam" 'personality 'inaudible) (cadr case))
        (save-excursion
          (search-backward "pear")
          (overlay-put (make-overlay (point) (+ 4 (point))) 'secret t))
        (let* ((last-command-event ?/)
               (last-command nil)
               (out (emacsvox-test--command-output (car case)))
               (split (eq (car case) 'nxml-split-element)))
          (unless split
            (should (string-search "fruit" (car out)))
            (should (string-search "hidden password" (car out)))
            (should-not (string-search "jam" (car out)))
            (dolist (part (list (car out) (nth 2 out) (nth 3 out)))
              (should-not (string-search "pear" part))))
          (goto-char (point-min))
          (search-forward "</")
          (dotimes (index (if split 2 1))
            (when (> index 0) (search-forward "<"))
            (should (looking-at-p "fruit:pearjam>"))
            (should (eq 'voice-animate (get-text-property (point) 'personality)))
            (let ((part (emacsvox-test--command-output
                         (lambda () (interactive)
                           (emacsvox-speak-region (point) (+ (point) 13))))))
              (should (string-search "fruit" (car part)))
              (should (string-search "hidden password" (car part)))
              (should-not (string-search "jam" (car part)))
              (should-not (string-search "pear" (car part)))))
          (goto-char (point-min))
          (should (string-search "pearjam" (car (emacsvox-test--command-output
                                                #'emacsvox-speak-line)))))))))

(ert-deftest emacsvox-nxml-completes-the-matching-end-name ()
  "Emacs can insert a whole name, its suffix or only the closing bracket."
  (require 'emacsvox-test-speech)
  (require 'rng-nxml)
  (dolist (prefix '("<" "</" "</le" "</leafpear"))
    (ert-info (prefix)
      (with-temp-buffer
        (nxml-mode)
        (setq-local voice-lock-mode t rng-complete-end-tags-after-< t)
        (unless rng-validate-mode (rng-validate-mode 1))
        (insert "<" (propertize "leaf" 'personality 'voice-animate)
                (propertize "pear" 'secret t) ">Text" prefix)
        (when (equal prefix "</le")
          (put-text-property (- (point) 2) (1- (point)) 'personality 'inaudible))
        (let* ((out (emacsvox-test--command-output (key-binding (kbd "C-M-i"))))
               (end (1- (point)))
               (review (emacsvox-test--command-output #'emacsvox-speak-line)))
          (should (equal (buffer-string) "<leafpear>Text</leafpear>"))
          (when (equal prefix "</le")
            (should (eq (get-text-property (- end 8) 'personality) 'inaudible)))
          (should (eq (get-text-property (- end 5) 'personality) 'voice-animate))
          (dolist (result (list out review))
            (should (string-search "hidden password" (car result)))
            (should (string-search "eaf" (car result)))
            (dolist (part (list (car result) (nth 2 result) (nth 3 result)))
              (should-not (string-search "pear" part)))))))))

(ert-deftest emacsvox-nxml-outline-feedback-is-target-aware ()
  "Hide and show commands retain distinct target-aware feedback."
  (let ((ems--interactive-fn-name 'nxml-show-all)
        events)
    (cl-letf (((symbol-function 'emacsvox-icon)
               (lambda (icon) (push (list 'icon icon) events)))
              ((symbol-function 'emacsvox-speak-line)
               (lambda () (push 'line events))))
      (emacsvox--advice-nxml-hide-all-text-content-after)
      (emacsvox--advice-nxml-show-all-after))
    (should
     (equal
      (nreverse events)
      '((icon open-object) line)))))

(ert-deftest emacsvox-nxml-outline-summary-keeps-overlays-local ()
  "Outline summaries speak both displays without leaking overlay state."
  (let ((old-bound (boundp 'o-close))
        (old-value (and (boundp 'o-close) (symbol-value 'o-close))))
    (unwind-protect
        (progn
          (when (boundp 'o-close)
            (makunbound 'o-close))
          (with-temp-buffer
            (insert "openxx\nnext")
            (put-text-property 1 2 'nxml-outline-state t)
            (let ((opening-overlay (make-overlay 1 2))
                  (closing-overlay (make-overlay 6 7))
                  events)
              (overlay-put opening-overlay 'display "Opening")
              (overlay-put closing-overlay 'display "Closing")
              (goto-char 1)
              (cl-letf (((symbol-function 'tts-speak)
                         (lambda (text) (push (list 'speak text) events)))
                        ((symbol-function 'emacsvox-icon)
                         (lambda (icon) (push (list 'icon icon) events))))
                (emacsvox-nxml-summarize-outline))
              (should
               (equal
                (nreverse events)
                '((speak "OpeningClosing") (icon ellipses))))))
          (should-not (boundp 'o-close)))
      (if old-bound
          (set 'o-close old-value)
        (when (boundp 'o-close)
          (makunbound 'o-close))))))

(provide 'emacsvox-nxml-tests)
;;; emacsvox-nxml-tests.el ends here

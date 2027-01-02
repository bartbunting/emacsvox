;;; emacsvox-info-tests.el --- Info advice tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Behaviour and registration coverage for migrated Info advice.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'info)

(let ((module
       (expand-file-name
        "../lisp/integrations/emacsvox-info.el"
        (file-name-directory (or load-file-name buffer-file-name)))))
  ;; Exercise source even when a compiled integration module exists.
  (load module nil nil))

(defconst emacsvox-test--info-node-targets
  '(info info-other-window info-apropos info-emacs-bug
    Info-toc Info-last Info-next-preorder Info-last-preorder
    Info-next-menu-item Info-last-menu-item
    info-display-manual
    Info-follow-reference
    Info-goto-node
    info-emacs-manual
    Info-top-node
    Info-final-node
    Info-up
    Info-goto-emacs-key-command-node
    Info-goto-emacs-command-node
    Info-history
    Info-virtual-index
    Info-directory
    Info-help
    Info-nth-menu-item
    Info-menu
    Info-follow-nearest-node
    Info-history-back
    Info-history-forward
    Info-backward-node
    Info-forward-node
    Info-next
    Info-prev)
  "Current interactive Info commands that select a node.")

(ert-deftest emacsvox-info-advice-is-directly-registered ()
  "Info advice is attached directly to the supported commands."
  (dolist
      (target
       (append
        emacsvox-test--info-node-targets
        '(Info-search Info-search-next Info-search-backward
          Info-index Info-index-next Info-summary
          Info-scroll-up
          Info-scroll-down
          Info-next-reference
          Info-prev-reference)))
    (ert-info ((symbol-name target))
      (should (commandp target))
      (should (advice-member-p 'emacsvox target)))))

(ert-deftest emacsvox-info-omits-stale-targets ()
  "Info variables and obsolete exits receive no module-specific advice."
  (should (boundp 'Info-menu-last-node))
  (should-not (fboundp 'Info-menu-last-node))
  (should-not
   (fboundp 'emacsvox--advice-Info-menu-last-node-after))
  (should-not (commandp 'Info-select-node))
  (should-not
   (fboundp 'emacsvox--advice-Info-select-node-after))
  (should
   (eq
    (indirect-function 'Info-exit)
    (indirect-function 'quit-window)))
  (should-not (fboundp 'emacsvox--advice-Info-exit-after)))

(defun emacsvox-test--info-guide (test)
  "Run TEST on a small manual with a long node and two index matches."
  (require 'emacsvox-test-speech)
  (let ((file (make-temp-file "orchard" nil ".info"))
        (buffer (generate-new-buffer " *orchard*"))
        (Info-use-header-line t) (Info-breadcrumbs-depth 0)
        (Info-save-history-flag nil) (Info-history-list nil)
        (Info-scroll-prefer-subnodes nil)
        (emacsvox-info-select-node-speak-chunk 'screenfull)
        (emacsvox-speak-messages nil))
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (with-temp-file file
            (insert "\037\nFile: orchard,  Node: Top,  Next: Harvest,  Up: (dir)\n\n"
                    "Orchard\n*******\n\n* Menu:\n\n* Harvest::\n* Sorting::\n* Index::\n\n"
                    "\037\nFile: orchard,  Node: Harvest,  Next: Sorting,  Prev: Top,  Up: Top\n\n"
                    "Harvest\n*******\n\nPick fruit here.\n")
            (dotimes (i 60)
              (insert (format "Row%02d " i)
                      (if (= i 8) (make-string (* 2 (frame-width)) ?x) "baskets") "\n"))
            (insert "\037\nFile: orchard,  Node: Sorting,  Next: Index,  Prev: Harvest,  Up: Top\n\n"
                    "Sorting\n*******\n\nSort fruit here.\n\n"
                    "\037\nFile: orchard,  Node: Index,  Prev: Sorting,  Up: Top\n\n"
                    "Index\n*****\n\n\0\b[index\0\b]\n* Menu:\n\n"
                    "* fruit: Harvest.     (line 6)\n"
                    "* fruit <1>: Sorting. (line 6)\n"))
          (info file buffer)
          (funcall test))
      (when (buffer-live-p buffer) (kill-buffer buffer))
      (delete-file file))))

(ert-deftest emacsvox-info-visit-and-reference-use-one-cue-after-the-stop ()
  "Follow a menu item, ignore unchanged positions and return to the same link."
  (emacsvox-test--info-guide
   (lambda ()
     (should-not (cadr (emacsvox-test--command-output #'Info-next-reference 0)))
     (dolist (step '((Info-next-reference "/large-movement." "Harvest")
                     (Info-follow-nearest-node "/open-object." "Pick")
                     (Info-history-back "/open-object." "Harvest")
                     (Info-history-forward "/open-object." "Pick")))
       (let* ((wire (car (emacsvox-test--command-output (car step))))
              (stop (string-search "s\n" wire))
              (cue (string-search (cadr step) wire)))
         (should (and stop cue (< stop cue)))
         (should-not (string-search (cadr step) wire (1+ cue)))
         (should (string-search (nth 2 step) wire))))
     (should (equal Info-current-node "Harvest"))
     (let ((emacsvox-info-select-node-speak-chunk 'node))
       (emacsvox-test--command-output #'Info-top-node)
       (should-not (cadr (emacsvox-test--command-output #'Info-top-node)))
       (should (string-search "Row59" (car (emacsvox-test--command-output #'Info-next))))))))

(ert-deftest emacsvox-info-search-repeat-and-index-use-the-match-line ()
  "Check changes of node, the first repeat with no history and an index wrap."
  (emacsvox-test--info-guide
   (lambda ()
     (let ((Info-search-history '("fruit")) (Info-warn-on-index-alternatives-wrap t))
       (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "fruit"))
                 ((symbol-function 'completing-read) (lambda (&rest _) "fruit")))
         (dolist (step '((Info-search "Pick") (Info-search-next "Sort")
                         (Info-search-backward "Sort") (Info-search-backward "Pick")
                         (Info-index "Pick") (Info-index-next "Sort")))
           (let* ((wire (car (emacsvox-test--command-output (car step))))
                  (cue (string-search "/search-hit." wire)))
             (should cue)
             (should-not (string-search "/search-hit." wire (1+ cue)))
             (should (string-search (cadr step) wire))))
         (should-not (cadr (emacsvox-test--command-output #'Info-index-next)))
         (let ((Info-search-history nil))
           (Info-goto-node "Top")
           (let* ((wire (car (emacsvox-test--command-output #'Info-search-next)))
                  (cue (string-search "/search-hit." wire)))
             (should cue)
             (should-not (string-search "/search-hit." wire (1+ cue))))))))))

(ert-deftest emacsvox-info-header-uses-the-displayed-links ()
  "Read Next, Prev and Up even when Info hides those fields in the node."
  (emacsvox-test--info-guide
   (lambda ()
     (Info-goto-node "Harvest")
     (let ((start (point))
           (wire (car (emacsvox-test--command-output #'emacsvox-info-speak-header))))
       (should (= start (point)))
       (dolist (label '("Next" "Sorting" "Prev" "Up"))
         (should (string-search label wire)))))))

(ert-deftest emacsvox-info-index-match-keeps-named-voice ()
  "An index match must retain its logical voice for routing and replay."
  (let* ((voice-lock-mode t)
         (entry (propertize "mark" 'face 'info-index-match))
         (text (emacsvox-aural-prepare-text entry))
         (plan (get-text-property 0 emacsvox-aural-concrete-plan-property text))
         (request (car (emacsvox-aural--build-structured-timeline
                        1 2 (list (list plan "mark" nil))))))
    (should (equal (plist-get (aref (plist-get request :spans) 0) :logical_voice_id)
                   "animate"))))

(ert-deftest emacsvox-info-window-follows-wrapped-rows-in-both-directions ()
  "Compare actual visible rows with speech, including a scroll that keeps point."
  (skip-unless (display-graphic-p))
  (emacsvox-test--info-guide
   (lambda ()
     (split-window-below 13)
     (redisplay t)
     (let ((scroll-preserve-screen-position nil) kept-point)
       (let ((wire (car (emacsvox-test--command-output #'Info-next))))
         (should (string-search "Pick" wire))
         (should-not (string-search "Row10" wire)))
       (redisplay t)
       (dolist (command '(Info-scroll-up Info-scroll-up Info-scroll-down Info-scroll-down))
         (let* ((start (window-start)) (old (point))
                (wire (car (emacsvox-test--command-output command))))
           (redisplay t)
           (when (and (= old (point)) (/= start (window-start))) (setq kept-point t))
           (let ((stop (string-search "s\n" wire)) (cue (string-search "/scroll." wire)))
             (should (and stop cue (< stop cue))))
           (let ((page (buffer-substring-no-properties (window-start) (window-end nil t))))
             (should (string-search "Row" page))
             (dotimes (i 60)
               (let ((label (format "Row%02d" i)))
                 (ert-info ((format "%s %s" command label))
                   (should (eq (not (string-search label wire))
                               (not (string-search label page))))))))))
       (should kept-point)))))

(ert-deftest emacsvox-info-summary-reads-each-page-before-returning ()
  "Space reads the next summary page.  A different key returns to Info."
  (skip-unless (display-graphic-p))
  (emacsvox-test--info-guide
   (lambda ()
     (let ((old (get-buffer "*Help*")) (source (current-buffer))
           (unread-command-events '(32 ?x)))
       (when old (with-current-buffer old (rename-buffer " *old help*" t)))
       (unwind-protect
           (progn
             (split-window-below 13)
             (redisplay t)
             (let* ((wire (car (emacsvox-test--command-output #'Info-summary)))
                    (cue (string-search "/help." wire))
                    (text (string-search "Info mode" wire))
                    (scroll (string-search "/scroll." wire)))
               (should (and cue text scroll (< cue text scroll)))
               (should (string-search "q {" wire scroll))
               (should (equal unread-command-events '(?x)))
               (should (eq (window-buffer) source))))
         (when (get-buffer "*Help*") (kill-buffer "*Help*"))
         (when old (with-current-buffer old (rename-buffer "*Help*"))))))))

(ert-deftest emacsvox-info-programmatic-moves-remain-quiet ()
  "Lisp helpers may visit several nodes to calculate one result."
  (emacsvox-test--info-guide
   (lambda ()
     (let (events)
       (cl-letf (((symbol-function 'emacsvox-aural-submit)
                  (lambda (&rest args) (push args events)))
                 ((symbol-function 'emacsvox-icon)
                  (lambda (icon) (push icon events))))
         (Info-next-reference)
         (Info-next)
         (Info-search "fruit")
         (should-not events))))))

(ert-deftest emacsvox-info-history-reads-from-the-restored-point ()
  "Returning to a node starts the screenful on the saved line."
  (emacsvox-test--info-guide
   (lambda ()
     (Info-next)
     (search-forward "Row03")
     (beginning-of-line)
     (let ((saved (point)))
       (Info-next)
       (let ((wire (car (emacsvox-test--command-output #'Info-history-back))))
         (should (= (point) saved))
         (should (string-search "Row03" wire))
         (should-not (string-search "Row02" wire)))))))

(defvar info-lookup-cache)
(defvar info-lookup-alist)
(defvar info-lookup-other-window-flag)
(defvar info-lookup-highlight-overlay)

(ert-deftest emacsvox-info-lookup-reads-the-definition-and-keeps-focus ()
  "Opening Info from Help can return focus to Help or leave it in Info."
  (require 'help-mode)
  (require 'info-look)
  (emacsvox-test--info-guide
   (lambda ()
     (let ((old (get-buffer "*info*")) (manual (current-buffer))
           (info-lookup-alist nil) (info-lookup-cache nil)
           (info-lookup-highlight-overlay nil))
       (info-lookup-add-help
        :topic 'symbol :mode 'emacs-lisp-only
        :doc-spec (list (list (format "(%s)Index" Info-current-file) nil "" "")))
       (when old (with-current-buffer old (rename-buffer " *old info*" t)))
       (unwind-protect
           (progn
             (rename-buffer "*info*")
             (with-temp-buffer
               (help-mode)
               (setq-local help-mode--current-data '(:symbol "fruit"))
               (let ((help (current-buffer)))
                 (dolist (other '(t nil))
                   (switch-to-buffer help)
                   (delete-other-windows)
                   (let* ((info-lookup-other-window-flag other)
                          (wire (car (emacsvox-test--command-output #'help-goto-lispref-info)))
                          (cue (string-search "/search-hit." wire)))
                     (should (eq (window-buffer) (if other help manual)))
                     (should cue)
                     (should-not (string-search "/search-hit." wire (1+ cue)))
                     (should (string-search "Pick" wire cue))))))
         (when old
           (with-current-buffer manual (rename-buffer " *orchard*" t))
           (with-current-buffer old (rename-buffer "*info*")))))))))

(ert-deftest emacsvox-info-reference-protects-marked-text ()
  "The destination label is audible live and stays out of records."
  (emacsvox-test--info-guide
   (lambda ()
     (save-excursion
       (search-forward "Sorting")
       (overlay-put (make-overlay (match-beginning 0) (match-end 0)) 'secret t))
     (Info-next-reference)
     (emacsvox-test--check-live-only
      (emacsvox-test--command-output #'Info-next-reference) "Sorting"))))

(ert-deftest emacsvox-info-index-keeps-the-match-count-with-the-line ()
  "Read the match before the native prompt to continue the search."
  (emacsvox-test--info-guide
   (lambda ()
     (let ((emacsvox-speak-messages t) (inhibit-message nil))
       (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "fruit")))
         (let* ((wire (car (emacsvox-test--command-output #'Info-index)))
                (line (string-search "Pick" wire))
                (hint (string-search "2 total" wire)))
           (should (and line hint (< line hint)))))))))

(provide 'emacsvox-info-tests)
;;; emacsvox-info-tests.el ends here

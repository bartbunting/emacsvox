;;; emacsvox-speak-tests.el --- Core tracked reading tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests for interruptible rest-of-buffer reading.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'bookmark)
(require 'emacsvox-speak)

(ert-deftest emacsvox-speak-mode-line-without-comint-settings ()
  "Buffer status works before Comint loads, including in an unadvised terminal."
  (let ((emacsvox-comint-autospeak nil)
        (emacsvox-mail-alert nil) spoken)
    ;; The dynamic binding restores the preceding state, bound or unbound.
    (makunbound 'emacsvox-comint-autospeak)
    (save-window-excursion
      (with-temp-buffer
        (set-window-buffer (selected-window) (current-buffer))
        (setq-local header-line-format nil mode-line-process nil visual-line-mode nil)
        (cl-letf (((symbol-function 'tts-stop) #'ignore)
                  ((symbol-function 'tts-speak) (lambda (text) (setq spoken text)))
                  ((symbol-function 'emacsvox-icon) #'ignore))
          (dolist (mode '(fundamental-mode comint-mode vterm-mode))
            (setq major-mode mode spoken nil)
            (emacsvox-speak-mode-line)
            (should (stringp spoken))
            (should-not (string-search "Autospeak" spoken))))))))

(ert-deftest emacsvox-reading-feedback-wire-retains-after-cue-and-gain ()
  "Row cues retain gain and a cancellable after anchor in one replacement packet."
  (require 'omnivox-voices)
  (let* ((process (make-pipe-process :name "wrapped-row-wire" :buffer nil :noquery t))
         (tts-speaker-process process)
         (emacsvox-use-icons t)
         (emacsvox-aural-submission-delivery-policy 'replaceable)
         (emacsvox-aural-submission-replacement-key 'speaker))
    (unwind-protect
        (progn
          (process-put process emacsvox-aural--structured-timeline-process-property 3)
          (process-put process emacsvox-aural--presentation-tone-process-property 2)
          (dolist (sound '(earcon tone))
            (let* ((values (emacsvox-reading-lines--merge
                            (list :last-sound sound :last-placement 'after :last-volume 0.35)))
                   (facts '(:wrapped-row last))
                   (context (plist-put (emacsvox-aural-capture-context nil 'navigation)
                                       :buffer-rules (list (emacsvox-reading-lines--rule 'last values))))
                   (plan (emacsvox-aural-compile-plan
                          (emacsvox-aural-resolve-active facts context) facts context))
                   (envelope (car (emacsvox-aural--build-structured-timeline
                                   1 1 (list (list plan "A final row" nil)))))
                   (actions (seq-filter (lambda (action) (member (plist-get action :type) '("audio" "tone")))
                                        (append (plist-get envelope :actions) nil))))
              (should (equal "replaceable" (plist-get envelope :delivery_policy)))
              (should (equal "speaker" (plist-get envelope :replacement_key)))
              (should (= 1 (length actions)))
              (should (= 0.35 (plist-get (car actions) :volume)))
              (should (equal (if (eq sound 'earcon) "audio" "tone") (plist-get (car actions) :type)))
              (should (equal "after" (plist-get (plist-get (car actions) :position) :affinity)))
              (should (equal "object" (plist-get (car actions) :lifecycle_anchor))))))
      (delete-process process))))

(ert-deftest emacsvox-reading-feedback-reports-unsupported-tone-gain ()
  "A timeline worker without tone gain is reported rather than promising playback."
  (let* ((process (make-pipe-process :name "wrapped-row-capabilities" :buffer nil :noquery t))
         (tts-speaker-process process)
         (values (emacsvox-reading-lines--merge '(:first-sound tone))))
    (unwind-protect
        (progn
          (process-put process emacsvox-aural--structured-timeline-process-property 3)
          (should (equal "Tone volume unavailable on this worker"
                         (emacsvox-reading-lines--sound-unavailable values 'first)))
          (process-put process emacsvox-aural--presentation-tone-process-property 2)
          (should-not (emacsvox-reading-lines--sound-unavailable values 'first)))
      (delete-process process))))

(ert-deftest emacsvox-reading-feedback-independent-timing-and-identity ()
  "Each row retains its own concrete sound and timing in a complete plan."
  (cl-letf (((symbol-function 'emacsvox-reading-lines--sound-unavailable) (lambda (&rest _) nil)))
    (dolist (type '(first middle last))
      (dolist (placement '(before alongside after))
        (let* ((values (emacsvox-reading-lines--merge
                        (list (emacsvox-reading-lines--key type 'placement) placement
                              :speech 'explicit)))
               (facts (list :wrapped-row type))
               (context (plist-put (emacsvox-aural-capture-context nil 'navigation)
                                   :buffer-rules (list (emacsvox-reading-lines--rule type values))))
               (plan (emacsvox-aural-compile-plan
                      (emacsvox-aural-resolve-active facts context) facts context))
               (actions (if (eq placement 'after) (emacsvox-aural-concrete-plan-after plan)
                          (emacsvox-aural-concrete-plan-before plan)))
               (sound (cl-find 'cue actions :key #'emacsvox-aural-concrete-action-kind)))
          (should sound)
          (should (eq (emacsvox-aural-concrete-action-audio-mode sound)
                      (if (eq placement 'before) 'insert 'overlay)))
          (should (= 0.6 (emacsvox-aural-concrete-action-requested-volume sound)))
          (should (stringp (emacsvox-aural-concrete-action-resource sound)))
          (should (cl-find 'speech (emacsvox-aural-concrete-plan-before plan)
                           :key #'emacsvox-aural-concrete-action-kind)))))))

(ert-deftest emacsvox-reading-feedback-entry-frequency-and-speech-only ()
  "Entry frequency includes middle-row jumps, suppresses repeats and resets."
  (with-temp-buffer
    (let ((emacsvox-reading-lines-overrides '(:frequency entry :speech brief :middle-sound off))
          (emacsvox-reading-lines--last-visit nil))
      (let* ((context (emacsvox-aural-capture-context nil 'navigation))
             (row '(:type middle :source-start 1))
             (first (emacsvox-reading-lines--presentation row context nil))
             (second (emacsvox-reading-lines--presentation row context nil)))
        (should (plist-get (car first) :buffer-rules))
        (should-not (plist-get (car second) :buffer-rules))
        (should (plist-get (car (emacsvox-reading-lines--presentation row context nil t)) :buffer-rules))
        (emacsvox-reading-lines--presentation '(:type complete :source-start 100) context nil)
        (should (plist-get (car (emacsvox-reading-lines--presentation row context nil)) :buffer-rules))))))

(ert-deftest emacsvox-reading-preferences-inherit-by-field ()
  "Buffer, major-mode and global choices combine without replacing other fields."
  (with-temp-buffer
    (let ((emacsvox-reading-lines-defaults '(:speech explicit :first-volume 0.2))
          (emacsvox-reading-lines-modes '((fundamental-mode :speech brief)))
          (emacsvox-reading-lines-overrides '(:last-sound off)))
      (let ((values (emacsvox-reading-lines--values)))
        (should (eq 'brief (plist-get values :speech)))
        (should (= 0.2 (plist-get values :first-volume)))
        (should (eq 'off (plist-get values :last-sound)))
        (should (eq 'earcon (plist-get values :middle-sound)))))))

(ert-deftest emacsvox-reading-explicit-mode-and-inheritance-restoration ()
  "Applying a mode controls motion and speech, and inheritance restores native state."
  (with-temp-buffer
    (let ((emacsvox-reading-lines-defaults nil) (emacsvox-reading-lines-modes nil))
      (setq-local line-move-visual nil)
      (setq emacsvox-reading-lines-overrides '(:mode visual))
      (emacsvox-reading-lines--apply-mode)
      (should visual-line-mode) (should line-move-visual)
      (setq emacsvox-reading-lines-overrides '(:mode source))
      (emacsvox-reading-lines--apply-mode)
      (should-not visual-line-mode) (should-not line-move-visual)
      (setq emacsvox-reading-lines-overrides nil)
      (emacsvox-reading-lines--apply-mode)
      (should-not visual-line-mode) (should-not line-move-visual))))

(ert-deftest emacsvox-reading-unavailable-sound-preserves-spoken-feedback ()
  "An unsupported sound is omitted, with its saved placement unchanged."
  (let* ((tts-speaker-process nil)
         (values (emacsvox-reading-lines--merge '(:first-placement after :speech brief)))
         (rule (emacsvox-reading-lines--rule 'first values)))
    (should (emacsvox-reading-lines--sound-unavailable values 'first))
    (should-not (plist-get (plist-get rule :render) :after))
    (should (plist-get (plist-get rule :render) :before))
    (should (eq 'after (plist-get values :first-placement)))))

(ert-deftest emacsvox-reading-long-prose-does-not-change-mode ()
  "Long prose speaks fully without prompting, modifying text, or enabling wrap."
  (with-temp-buffer
    (insert (make-string 600 ?a))
    (let ((tts-punctuation-mode 'all) (emacsvox-audio-indentation nil)
          spoken)
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) (ert-fail "Unexpected prompt"))))
        (emacsvox-speak-line-with-speaker (lambda (text) (setq spoken text))))
      (should (= 600 (length spoken)))
      (should-not visual-line-mode))))

(ert-deftest emacsvox-reading-nontext-confirmation-can-decline ()
  "Declining a suspicious line prevents speech without changing the mode."
  (with-temp-buffer
    (insert "text" (make-string 600 1))
    (let ((tts-punctuation-mode 'all) (emacsvox-audio-indentation nil)
          prompted spoken)
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) (setq prompted t) nil)))
        (emacsvox-speak-line-with-speaker (lambda (text) (setq spoken text))))
      (should prompted)
      (should-not spoken)
      (should-not visual-line-mode))))

(ert-deftest emacsvox-reading-hidden-text-is-not-continuation ()
  "Hidden source text does not turn a complete visible line into a first row."
  (with-temp-buffer
    (insert "visible hidden")
    (put-text-property 8 (point-max) 'invisible t)
    (should (eq 'complete (plist-get (emacsvox-speak--visual-row 1 8) :type)))))

(ert-deftest emacsvox-character-feedback-names-org-apostrophes ()
  "Typing and arrow navigation name apostrophes regardless of prose level."
  (require 'org)
  (require 'emacsvox-advice)
  (dolist (mode '(fundamental-mode org-mode))
    (dolist (level '(none some all))
      (with-temp-buffer
        ;; Major-mode speech setup is outside this command-level fixture.
        (let ((org-mode-hook nil)) (funcall mode))
        (let ((tts-punctuation-mode level)
              (emacsvox-character-echo t)
              (emacsvox-word-echo nil)
              (emacsvox-delayed-phonetic-mode nil)
              (post-self-insert-hook '(emacsvox-post-self-insert-hook))
              spoken)
          (cl-letf (((symbol-function 'tts-letter)
                     (lambda (text) (push (list 'letter text) spoken)))
                    ((symbol-function 'tts-dispatch)
                     (lambda (text) (push (list 'dispatch text) spoken)))
                    ((symbol-function 'tts-speak)
                     (lambda (text) (push (list 'speech text) spoken)))
                    ((symbol-function 'tts-stop) #'ignore)
                    ((symbol-function 'emacsvox-icon) #'ignore))
            (let ((noninteractive nil)
                  (executing-kbd-macro nil)
                  (last-command-event ?'))
              (call-interactively #'self-insert-command))
            (should (equal (buffer-string) "'"))
            (should (equal spoken '((speech "apostrophe"))))
            (insert "x")
            (goto-char (point-min))
            (insert "x")
            (setq spoken nil)
            (goto-char (point-min))
            (call-interactively #'forward-char)
            (should (equal spoken '((speech "apostrophe"))))
            (setq spoken nil)
            (goto-char (1- (point-max)))
            (call-interactively #'backward-char)
            (should (equal spoken '((speech "apostrophe"))))
            (setq spoken nil)
            (emacsvox-speak-char)
            (should (equal spoken '((speech "apostrophe"))))))))))

(ert-deftest emacsvox-character-feedback-ignores-mode-syntax-for-letters-and-symbols ()
  "Mode syntax cannot turn symbols into letters or stop letter/digit speech."
  (with-temp-buffer
    (set-syntax-table (copy-syntax-table))
    (let ((tts-unicode-untouched-charsets '(ascii unicode))
          (tts-handle-unicode t)
          (emacsvox-delayed-phonetic-mode nil)
          spoken)
      (cl-letf (((symbol-function 'tts-letter)
                 (lambda (text) (push (list 'letter text) spoken)))
                ((symbol-function 'tts-dispatch)
                 (lambda (text) (push (list 'dispatch text) spoken)))
                ((symbol-function 'tts-speak)
                 (lambda (text) (push (list 'speech text) spoken))))
        (dolist (char '(?a ?A ?é ?ǅ ?ʰ ?中 ?7 ?٧ ?Ⅷ ?²))
          (modify-syntax-entry char ".")
          (setq spoken nil)
          (emacsvox-speak-this-char char)
          (should (equal spoken (list (list 'letter (char-to-string char)))))))
      (dolist (char '(?' ?_ ?$ ?+ ?’))
        (modify-syntax-entry char "w")
        (cl-letf (((symbol-function 'tts-letter)
                   (lambda (_) (ert-fail "Punctuation sent as a letter")))
                  ((symbol-function 'tts-dispatch)
                   (lambda (text) (setq spoken text)))
                  ((symbol-function 'tts-speak)
                   (lambda (text) (setq spoken text))))
          (setq spoken nil)
          (emacsvox-speak-this-char char)
          (should (equal spoken (if (> char 128)
                                    (tts-unicode-name-for-char char)
                                  (tts-char-to-speech char)))))))))

(ert-deftest emacsvox-character-feedback-retains-unicode-and-digit-settings ()
  "Charset exclusions still name letters, and explicit digit phonetics survive."
  (with-temp-buffer
    (let ((tts-unicode-untouched-charsets '(ascii))
          (tts-handle-unicode t)
          spoken)
      (cl-letf (((symbol-function 'tts-letter)
                 (lambda (_) (ert-fail "Excluded character sent as a letter")))
                ((symbol-function 'tts-speak)
                 (lambda (text) (push text spoken))))
        (emacsvox-speak-this-char ?é)
        (insert "7")
        (goto-char (point-min))
        (emacsvox-speak-char)
        (should (equal spoken '("seven" "latin small letter e with acute")))))))

(defun emacsvox-speak-tests--with-cycle-buffers (test)
  "Call TEST with four displayed-in-order buffers in a unique major mode."
  (let* ((mode (make-symbol "cycle-test-mode"))
         (buffers
          (mapcar
           (lambda (name)
             (let ((buffer (generate-new-buffer name)))
               (with-current-buffer buffer (setq major-mode mode))
               buffer))
           '("cycle-A" "cycle-B" "cycle-C" "cycle-D"))))
    (unwind-protect
        (save-window-excursion
          (dolist (buffer (reverse buffers)) (switch-to-buffer buffer))
          (cl-letf (((symbol-function 'emacsvox-icon) #'ignore)
                    ((symbol-function 'emacsvox-speak-mode-line) #'ignore)
                    ((symbol-function 'emacsvox-speak-line) #'ignore))
            (funcall test buffers)))
      (dolist (buffer buffers)
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest emacsvox-buffer-cycle-visits-every-matching-buffer-in-both-directions ()
  "Each direction traverses the entire mode-specific cycle and wraps."
  (dolist (direction '(next previous))
    (emacsvox-speak-tests--with-cycle-buffers
     (lambda (buffers)
       (let ((expected (if (eq direction 'next)
                           (append (cdr buffers) (list (car buffers)))
                         (append (reverse (cdr buffers)) (list (car buffers)))))
             (command (if (eq direction 'next)
                          #'emacsvox-cycle-to-next-buffer
                        #'emacsvox-cycle-to-previous-buffer)))
         (dolist (buffer expected)
           (call-interactively command)
           (should (eq (current-buffer) buffer))))))))

(ert-deftest emacsvox-buffer-cycle-directions-are-inverses ()
  "Changing direction returns to the buffer just left, from every position."
  (emacsvox-speak-tests--with-cycle-buffers
   (lambda (_buffers)
     (dotimes (_ 4)
       (let ((start (current-buffer)))
         (emacsvox-cycle-to-next-buffer)
         (emacsvox-cycle-to-previous-buffer)
         (should (eq (current-buffer) start))
         (emacsvox-cycle-to-previous-buffer)
         (emacsvox-cycle-to-next-buffer)
         (should (eq (current-buffer) start)))
       (emacsvox-cycle-to-next-buffer)))))

(ert-deftest emacsvox-buffer-cycle-skips-other-modes-and-killed-buffers ()
  "The live buffer list remains authoritative when candidates change."
  (emacsvox-speak-tests--with-cycle-buffers
   (lambda (buffers)
     (with-current-buffer (nth 1 buffers) (setq major-mode 'fundamental-mode))
     (kill-buffer (nth 2 buffers))
     (emacsvox-cycle-to-next-buffer)
     (should (eq (current-buffer) (nth 3 buffers)))
     (emacsvox-cycle-to-next-buffer)
     (should (eq (current-buffer) (car buffers)))
     (emacsvox-cycle-to-previous-buffer)
     (should (eq (current-buffer) (nth 3 buffers))))))

(ert-deftest emacsvox-buffer-cycle-single-candidate-does-not-switch ()
  "No matching alternative leaves the current buffer and order unchanged."
  (emacsvox-speak-tests--with-cycle-buffers
   (lambda (buffers)
     (mapc #'kill-buffer (cdr buffers))
     (let ((order (buffer-list (selected-frame))))
       (should-error (emacsvox-cycle-to-next-buffer))
       (should-error (emacsvox-cycle-to-previous-buffer))
       (should (eq (current-buffer) (car buffers)))
       (should (equal order (buffer-list (selected-frame))))))))

(ert-deftest emacsvox-buffer-cycle-repeats-with-bare-keys-and-exits ()
  "Actual prefix and repeat keys cycle in both directions, then yield typing."
  (emacsvox-speak-tests--with-cycle-buffers
   (lambda (buffers)
     (let ((global-map (copy-keymap (current-global-map)))
           (overriding-terminal-local-map nil)
           (pre-command-hook nil)
           (post-command-hook nil))
       (define-key global-map (kbd "C-e") emacsvox-keymap)
       (execute-kbd-macro (kbd "C-e n n"))
       (should (eq (current-buffer) (nth 2 buffers)))
       (execute-kbd-macro (kbd "p"))
       (should (eq (current-buffer) (nth 1 buffers)))
       (execute-kbd-macro (kbd "n n n"))
       (should (eq (current-buffer) (car buffers)))
       (execute-kbd-macro (kbd "x n"))
       (should (eq (current-buffer) (car buffers)))
       (should (equal (buffer-string) "xn"))
       (should-not overriding-terminal-local-map)))))

(ert-deftest emacsvox-show-point-facts-classify-text-boundaries ()
  "Point facts distinguish beginning, interior, end, and empty positions."
  (let ((emacsvox-show-point t)
        (emacsvox-show-point-presentation 'tone))
    (dolist
        (case
         '((10 10 14 beginning before)
           (12 10 14 interior before)
           (14 10 14 end after)
           (10 10 10 empty before)))
      (let ((facts
             (emacsvox-speak--point-facts
              (nth 0 case) (nth 1 case) (nth 2 case))))
        (should (equal (plist-get facts :events) '(point-located)))
        (should (eq (plist-get facts :point-position) (nth 3 case)))
        (should (eq (plist-get facts :point-boundary) (nth 4 case)))
        (should (eq (plist-get facts :point-presentation) 'tone)))))
  (let ((emacsvox-show-point nil))
    (should-not (emacsvox-speak--point-facts 1 1 2)))
  (let ((emacsvox-show-point t)
        (emacsvox-show-point-presentation 'none))
    (should-not (emacsvox-speak--point-facts 1 1 2))))

(ert-deftest emacsvox-show-point-annotation-composes-with-local-facts ()
  "The point marker occupies one character and preserves provider facts."
  (let* ((emacsvox-show-point t)
         (emacsvox-show-point-presentation 'earcon)
         (text (copy-sequence "abc"))
         (facts (emacsvox-speak--point-facts 12 10 13)))
    (add-text-properties
     2 3
     (list emacsvox-aural-facts-property '(:role heading :level 2))
     text)
    (emacsvox-speak--annotate-point text 12 10 13 facts)
    (should-not
     (get-text-property 1 emacsvox-aural-facts-property text))
    (let ((merged
           (get-text-property 2 emacsvox-aural-facts-property text)))
      (should (eq (plist-get merged :role) 'heading))
      (should (= (plist-get merged :level) 2))
      (should (equal (plist-get merged :events) '(point-located)))
      (should (eq (plist-get merged :point-position) 'interior))
      (should (eq (plist-get merged :point-presentation) 'earcon)))))

(ert-deftest emacsvox-set-show-point-presentation-supports-local-and-global ()
  "The selector changes one buffer unless a global default is requested."
  (let ((original (default-value 'emacsvox-show-point-presentation)))
    (unwind-protect
        (with-temp-buffer
          (setq-local emacsvox-show-point-presentation 'voice)
          (should
           (eq (emacsvox-set-show-point-presentation 'tone) 'tone))
          (should (local-variable-p 'emacsvox-show-point-presentation))
          (should (eq emacsvox-show-point-presentation 'tone))
          (emacsvox-set-show-point-presentation 'earcon t)
          (should (eq emacsvox-show-point-presentation 'earcon))
          (should
           (eq
            (default-value 'emacsvox-show-point-presentation)
            'earcon))
          (should-error
           (emacsvox-set-show-point-presentation 'unknown)
           :type 'user-error))
      (set-default 'emacsvox-show-point-presentation original))))

(ert-deftest emacsvox-set-indentation-presentation-supports-local-and-global ()
  "The indentation selector changes one buffer or its global default."
  (let ((original (default-value 'emacsvox-indentation-presentation)))
    (unwind-protect
        (with-temp-buffer
          (setq-local emacsvox-indentation-presentation 'spoken)
          (should
           (eq
            (emacsvox-set-indentation-presentation 'pitch-tone)
            'pitch-tone))
          (should (local-variable-p 'emacsvox-indentation-presentation))
          (should (eq emacsvox-indentation-presentation 'pitch-tone))
          (emacsvox-set-indentation-presentation 'duration-tone t)
          (should (eq emacsvox-indentation-presentation 'duration-tone))
          (should
           (eq
            (default-value 'emacsvox-indentation-presentation)
            'duration-tone))
          (should-error
           (emacsvox-set-indentation-presentation 'unknown)
           :type 'user-error))
      (set-default 'emacsvox-indentation-presentation original))))

(ert-deftest emacsvox-set-indentation-tone-timing-supports-local-and-global ()
  "Timing can vary by buffer without changing the presentation or enabling it."
  (let ((original (default-value 'emacsvox-indentation-tone-timing)))
    (unwind-protect
        (with-temp-buffer
          (setq-local emacsvox-indentation-presentation 'spoken)
          (setq-local emacsvox-audio-indentation nil)
          (should (eq (emacsvox-set-indentation-tone-timing 'insert) 'insert))
          (should (local-variable-p 'emacsvox-indentation-tone-timing))
          (should (eq (default-value 'emacsvox-indentation-tone-timing) original))
          (with-temp-buffer
            (should (eq emacsvox-indentation-tone-timing original)))
          (emacsvox-set-indentation-tone-timing 'overlay t)
          (should (eq emacsvox-indentation-tone-timing 'overlay))
          (with-temp-buffer
            (should (eq emacsvox-indentation-tone-timing 'overlay)))
          (should-error (emacsvox-set-indentation-tone-timing 'unknown)
                        :type 'user-error)
          (should (eq emacsvox-indentation-tone-timing 'overlay))
          (should (eq emacsvox-indentation-presentation 'spoken))
          (should-not emacsvox-audio-indentation))
      (set-default 'emacsvox-indentation-tone-timing original))))

(ert-deftest emacsvox-indentation-tone-timing-previews-without-enabling ()
  "The timing selector previews a tone even when indentation feedback is off."
  (with-temp-buffer
    (setq-local emacsvox-audio-indentation nil)
    (setq-local emacsvox-indentation-presentation 'spoken)
    (let ((native-comp-enable-subr-trampolines nil)
          preview)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (&rest _) "Before speech"))
                ((symbol-function 'called-interactively-p)
                 (lambda (&rest _) t))
                ((symbol-function 'tts-speak)
                 (lambda (text) (setq preview text))))
        (call-interactively #'emacsvox-set-indentation-tone-timing))
      (let ((facts (get-text-property 4 emacsvox-aural-facts-property preview)))
        (should (eq (plist-get facts :indentation-tone-timing) 'insert))
        (should (eq (plist-get facts :indentation-presentation) 'pitch-tone)))
      (should-not emacsvox-audio-indentation)
      (should (eq emacsvox-indentation-presentation 'spoken)))))

(ert-deftest emacsvox-indentation-facts-calibrate-duration-and-pitch-tones ()
  "Indentation modes publish stable duration or rising-pitch tone facts."
  (let ((emacsvox-audio-indentation t)
        (emacsvox-indentation-pitch-tone-base 250.0)
        (emacsvox-indentation-pitch-tone-semitones-per-column 1.0)
        (emacsvox-indentation-pitch-tone-maximum 500.0)
        (emacsvox-indentation-pitch-tone-duration 10))
    (let* ((emacsvox-indentation-presentation 'duration-tone)
           (shallow (emacsvox-speak--indentation-facts 1))
           (deeper (emacsvox-speak--indentation-facts 5)))
      (should (= (plist-get shallow :indentation-tone-pitch) 250.0))
      (should (= (plist-get deeper :indentation-tone-pitch) 250.0))
      (should (= (plist-get shallow :indentation-tone-duration) 70))
      (should (= (plist-get deeper :indentation-tone-duration) 150)))
    (let* ((emacsvox-indentation-presentation 'pitch-tone)
           (shallow (emacsvox-speak--indentation-facts 1))
           (deeper (emacsvox-speak--indentation-facts 5))
           (capped (emacsvox-speak--indentation-facts 100))
           (minimum-duration
            (emacsvox-speak--blank-line-tone-duration)))
      (should (= (plist-get shallow :indentation-tone-pitch) 250.0))
      (should
       (>
        (plist-get deeper :indentation-tone-pitch)
        (plist-get shallow :indentation-tone-pitch)))
      (should (= (plist-get capped :indentation-tone-pitch) 500.0))
      (should
       (=
        (plist-get shallow :indentation-tone-duration)
        minimum-duration)))
    (let ((emacsvox-indentation-presentation 'spoken))
      (let ((facts (emacsvox-speak--indentation-facts 3)))
        (should (= (plist-get facts :indentation-columns) 3))
        (should-not (plist-member facts :indentation-tone-pitch))))
    (let ((emacsvox-indentation-presentation 'custom))
      (should
       (equal
        (emacsvox-speak--indentation-facts 2)
        '(:events (indentation-located)
          :indentation-columns 2
          :indentation-presentation custom))))
    (let ((emacsvox-indentation-presentation 'none))
      (should-not (emacsvox-speak--indentation-facts 2)))
    (let ((emacsvox-audio-indentation nil)
          (emacsvox-indentation-presentation 'pitch-tone))
      (should-not (emacsvox-speak--indentation-facts 2)))))

(ert-deftest emacsvox-indentation-annotation-composes-at-content-boundary ()
  "Indentation facts merge before content without replacing source text."
  (let* ((text (copy-sequence "  value"))
         (facts
          '(:events (indentation-located)
            :indentation-columns 2
            :indentation-presentation spoken)))
    (add-text-properties
     2 3
     (list
      emacsvox-aural-facts-property
      '(:events (point-located) :point-position beginning))
     text)
    (emacsvox-speak--annotate-indentation text facts)
    (should (equal (substring-no-properties text) "  value"))
    (should-not
     (get-text-property 0 emacsvox-aural-facts-property text))
    (let ((merged
           (get-text-property 2 emacsvox-aural-facts-property text)))
      (should (memq 'point-located (plist-get merged :events)))
      (should (memq 'indentation-located (plist-get merged :events)))
      (should (= (plist-get merged :indentation-columns) 2)))
    (let ((following
           (get-text-property 3 emacsvox-aural-facts-property text)))
      (should
       (equal (plist-get following :events) '(indentation-located)))
      (should-not (memq 'point-located (plist-get following :events)))
      (should (= (plist-get following :indentation-columns) 2)))))

(ert-deftest emacsvox-indentation-preview-uses-representative-depth ()
  "The selector audition is useful even on an unindented current line."
  (let ((emacsvox-audio-indentation t)
        (emacsvox-indentation-presentation 'pitch-tone)
        spoken)
    (cl-letf (((symbol-function 'tts-speak)
               (lambda (text) (setq spoken text))))
      (emacsvox-speak--preview-indentation-presentation))
    (should
     (equal
      (substring-no-properties spoken)
      "    indentation preview"))
    (let ((facts
           (get-text-property
            4 emacsvox-aural-facts-property spoken)))
      (should (memq 'indentation-located (plist-get facts :events)))
      (should (= (plist-get facts :indentation-columns) 4))
      (should (eq (plist-get facts :indentation-presentation) 'pitch-tone))
      (should (numberp (plist-get facts :indentation-tone-pitch)))
      (should (integerp (plist-get facts :indentation-tone-duration))))))

(ert-deftest emacsvox-line-indentation-no-longer-injects-spoken-text ()
  "Line extraction leaves source intact and publishes indentation facts."
  (with-temp-buffer
    (insert "  value")
    (goto-char (point-min))
    (let ((emacsvox-audio-indentation t)
          (emacsvox-indentation-presentation 'spoken)
          (emacsvox-show-point nil)
          (tts-punctuation-mode 'all)
          spoken)
      (emacsvox-speak-line-with-speaker
       (lambda (text) (setq spoken text)))
      (should (equal (substring-no-properties spoken) "  value"))
      (let ((facts
             (get-text-property
              2 emacsvox-aural-facts-property spoken)))
        (should (equal (plist-get facts :events) '(indentation-located)))
        (should (= (plist-get facts :indentation-columns) 2))
        (should (eq (plist-get facts :indentation-presentation) 'spoken))))))

(ert-deftest emacsvox-spelling-publishes-capitals-without-spoken-prefixes ()
  "Spelling preserves uppercase source text for the selected aural cue."
  (let (spoken)
    (cl-letf
        (((symbol-function 'tts-speak)
          (lambda (text) (setq spoken text))))
      (emacsvox-speak-spell-word "Ab"))
    (should (equal (substring-no-properties spoken) "A b "))
    (should-not (string-match-p "cap" spoken))
    (should (eq (get-text-property 0 'personality spoken) 'voice-animate))
    (let* ((tts-caps t)
           (emacsvox-capitalization-presentation 'tone)
           (annotated (tts--annotate-capitalization spoken))
           (positioned
            (get-text-property
             0 emacsvox-aural-positioned-facts-property annotated))
           (facts (car positioned)))
      (should (= (length positioned) 1))
      (should (eq (plist-get facts :capitalization-kind) 'capital))
      (should (eq (plist-get facts :capitalization-presentation) 'tone)))))

(ert-deftest emacsvox-phonetic-words-preserve-capitalization-semantically ()
  "Uppercase phonetic words retain a capital boundary instead of saying cap."
  (should (equal (emacsvox-get-phonetic-string ?a) "alpha"))
  (should (equal (emacsvox-get-phonetic-string ?A) "Alpha"))
  (let* ((tts-caps t)
         (emacsvox-capitalization-presentation 'spoken-tone)
         (annotated
          (tts--annotate-capitalization
           (emacsvox-get-phonetic-string ?A)))
         (facts
          (get-text-property
           0 emacsvox-aural-facts-property annotated)))
    (should (eq (plist-get facts :capitalization-kind) 'capital))
    (should
     (eq
      (plist-get facts :capitalization-presentation)
      'spoken-tone))))

(defmacro emacsvox-speak-tests--with-delayed-phonetics (&rest body)
  "Run BODY with captured speech and manually expirable idle timers."
  (declare (indent 0) (debug t))
  `(let ((was-enabled emacsvox-delayed-phonetic-mode))
     (unwind-protect
         (progn
           (emacsvox-delayed-phonetic-mode -1)
           (let ((emacsvox-delayed-phonetic-mode nil)
                 (emacsvox-delayed-phonetic-delay 0.75)
                 (emacsvox--delayed-phonetic-timer nil)
                 (emacsvox--delayed-phonetic-request nil)
                 (emacsvox-aural-submission-occasion nil)
                 (tts-quiet nil)
                 (tts-speaker-process nil)
                 spoken scheduled)
             (save-window-excursion
               (with-temp-buffer
                 (switch-to-buffer (current-buffer))
                 (insert " abA.1")
                 (goto-char 2)
                 (cl-letf
                     (((symbol-function 'tts-letter)
                       (lambda (text) (push (list 'letter text) spoken)))
                      ((symbol-function 'tts-speak)
                       (lambda (text) (push (list 'phonetic text) spoken)))
                      ((symbol-function 'tts-dispatch) #'ignore)
                      ((symbol-function 'tts-stop) #'ignore)
                      ((symbol-function 'emacsvox-icon) #'ignore)
                      ((symbol-function 'input-pending-p) (lambda (&rest _) nil))
                      ((symbol-function 'run-with-idle-timer)
                       (lambda (delay repeat function &rest arguments)
                         (let ((timer (timer-create)))
                           (timer-set-function timer function arguments)
                           (push (list delay repeat timer) scheduled)
                           timer))))
                   (unwind-protect
                       (progn (emacsvox-delayed-phonetic-mode 1) ,@body)
                     (emacsvox-delayed-phonetic-mode -1)))))))
       (emacsvox-delayed-phonetic-mode (if was-enabled 1 -1)))))

(defun emacsvox-speak-tests--expire-phonetics (timer)
  "Invoke captured TIMER, even if cancellation has already made it stale."
  (apply (timer--function timer) (timer--args timer)))

(ert-deftest emacsvox-delayed-phonetics-transient-review-keeps-menu-focus ()
  "A virtual review cursor gets normal phonetics only while still current."
  (require 'emacsvox-transient)
  (dolist (change '(nil character word repeat start end selection close redraw stop disabled))
    (emacsvox-speak-tests--with-delayed-phonetics
      (let* ((origin (selected-window))
             (origin-point (point))
             (menu (generate-new-buffer " *phonetic menu*"))
             (transient--window (split-window-right))
             (transient--prefix (make-instance 'transient-prefix :command #'ignore))
             (emacsvox-transient-verbose-descriptions nil))
        (unwind-protect
            (progn
              (with-current-buffer menu
                (insert-text-button
                 "x New item" 'button-data
                 (make-instance 'transient-suffix
                                :key "x" :description "New item" :command #'ignore))
                (goto-char (point-min)))
              (set-window-buffer transient--window menu)
              (emacsvox-transient--review-next-character 1)
              (should (equal spoken '((letter "N"))))
              (should (eq origin (selected-window)))
              (should (= origin-point (point)))
              (should (= 1 (window-point transient--window)))
              (should (= (caar scheduled) emacsvox-delayed-phonetic-delay))
              (let ((timer (nth 2 (car scheduled))))
                (cl-letf (((symbol-function 'emacsvox-aural-submit) #'ignore))
                  (pcase change
                    ('character (emacsvox-transient--review-next-character 1))
                    ('word (emacsvox-transient--review-next-word 1))
                    ('repeat (emacsvox-transient--repeat-item))
                    ('start (emacsvox-transient--review-beginning))
                    ('end (emacsvox-transient--review-end))
                    ('selection (with-current-buffer menu
                                  (setq emacsvox-transient--review-state nil)))
                    ('close (setq transient--prefix nil))
                    ('redraw (with-current-buffer menu (insert "changed")))
                    ('stop (tts-stop))
                    ('disabled (emacsvox-delayed-phonetic-mode -1))))
                (emacsvox-speak-tests--expire-phonetics timer)
                (ert-info ((format "Review change: %S" change))
                  (if change
                      (should-not (assq 'phonetic spoken))
                    (should (equal (car spoken) '(phonetic "November")))
                    ;; Expiring the same request again must not repeat it.
                    (emacsvox-speak-tests--expire-phonetics timer)
                    (should (= (length spoken) 2))))))
          (when (window-live-p transient--window) (delete-window transient--window))
          (kill-buffer menu))))))

(ert-deftest emacsvox-delayed-phonetics-navigation-is-once-and-configurable ()
  "Navigation speaks normally, then the existing phonetic name once."
  (emacsvox-speak-tests--with-delayed-phonetics
    (let ((emacsvox-aural-submission-occasion 'navigation))
      (emacsvox-speak-char t))
    (should (equal spoken '((letter "a"))))
    (should (equal (seq-take (car scheduled) 2) '(0.75 nil)))
    (let ((timer (nth 2 (car scheduled))))
      (emacsvox-speak-tests--expire-phonetics timer)
      (emacsvox-speak-tests--expire-phonetics timer))
    (should (equal (reverse spoken) '((letter "a") (phonetic "alpha"))))))

(ert-deftest emacsvox-delayed-phonetics-follows-interactive-character-motion ()
  "Actual character motion arms descriptions; deletion does not."
  (require 'emacsvox-advice)
  (emacsvox-speak-tests--with-delayed-phonetics
    (goto-char 1)
    (call-interactively #'forward-char)
    (should (equal spoken '((letter "a"))))
    (emacsvox-speak-tests--expire-phonetics (nth 2 (car scheduled)))
    (should (equal (car spoken) '(phonetic "alpha")))
    (setq scheduled nil)
    (cl-letf (((symbol-function 'emacsvox-speak-edit-operation) #'ignore))
      (call-interactively #'delete-char))
    (should-not scheduled)))

(ert-deftest emacsvox-delayed-phonetics-rapid-navigation-keeps-last-letter ()
  "A stale callback cannot describe the previous character or cancel the new one."
  (emacsvox-speak-tests--with-delayed-phonetics
    (let ((emacsvox-aural-submission-occasion 'navigation))
      (emacsvox-speak-char t)
      (goto-char 4)
      (emacsvox-speak-char t))
    (emacsvox-speak-tests--expire-phonetics (nth 2 (cadr scheduled)))
    (should (equal (reverse spoken) '((letter "a") (letter "A"))))
    (emacsvox-speak-tests--expire-phonetics (nth 2 (car scheduled)))
    (should (equal (car spoken) '(phonetic "Alpha")))))

(ert-deftest emacsvox-delayed-phonetics-cancels-on-input-including-prefix ()
  "Input cancels even before a complete command invokes its pre-command hook."
  (dolist (kind '(command prefix queued))
    (emacsvox-speak-tests--with-delayed-phonetics
      (let ((emacsvox-aural-submission-occasion 'navigation))
        (emacsvox-speak-char t))
      (let ((timer (nth 2 (car scheduled))))
        (pcase kind
          ('command
           (run-hooks 'pre-command-hook)
           (emacsvox-speak-tests--expire-phonetics timer))
          ('prefix
           (let ((num-nonmacro-input-events (1+ num-nonmacro-input-events)))
             (emacsvox-speak-tests--expire-phonetics timer)))
          ('queued
           (cl-letf (((symbol-function 'input-pending-p) (lambda (&rest _) t)))
             (emacsvox-speak-tests--expire-phonetics timer)))))
      (should (equal spoken '((letter "a")))))))

(ert-deftest emacsvox-delayed-phonetics-cancels-on-new-speech-stop-and-disable ()
  "Speech replacement, stop and disable all invalidate the pending callback."
  (dolist (action (list (lambda () (tts-speak "new speech"))
                       (lambda () (tts-letter "b"))
                       (lambda () (tts-dispatch "other text"))
                       #'tts-stop
                       (lambda () (emacsvox-delayed-phonetic-mode -1))))
    (emacsvox-speak-tests--with-delayed-phonetics
      (let ((emacsvox-aural-submission-occasion 'navigation))
        (emacsvox-speak-char t))
      (funcall action)
      (let ((before (copy-tree spoken)))
        (emacsvox-speak-tests--expire-phonetics (nth 2 (car scheduled)))
        (should (equal spoken before)))
      (should-not emacsvox--delayed-phonetic-request))))

(ert-deftest emacsvox-delayed-phonetics-allows-background-fontification ()
  "Changes to highlighting alone do not invalidate the navigated letter."
  (emacsvox-speak-tests--with-delayed-phonetics
    (let ((emacsvox-aural-submission-occasion 'navigation))
      (emacsvox-speak-char t))
    (put-text-property 2 3 'face 'font-lock-keyword-face)
    (emacsvox-speak-tests--expire-phonetics (nth 2 (car scheduled)))
    (should (equal (reverse spoken) '((letter "a") (phonetic "alpha"))))))

(ert-deftest emacsvox-delayed-phonetics-rejects-changed-source-and-context ()
  "Point, text, source window, speech generation and mute changes suppress speech."
  (dolist (kind '(point text display buffer window submission quiet process killed))
    (emacsvox-speak-tests--with-delayed-phonetics
      (let ((emacsvox-aural-submission-occasion 'navigation))
        (emacsvox-speak-char t))
      (let ((source (current-buffer)))
        (pcase kind
          ('point (goto-char 3))
          ('text (save-excursion (insert "z")))
          ('display (put-text-property 2 3 'display "replacement"))
          ('buffer (switch-to-buffer (get-buffer-create " *phonetics-other*")))
          ('window (select-window (split-window)))
          ('submission (cl-incf emacsvox-aural--submission-sequence))
          ('quiet (setq tts-quiet t))
          ('process (setq tts-speaker-process 'different-process))
          ('killed (kill-buffer source)))
        (emacsvox-speak-tests--expire-phonetics (nth 2 (car scheduled)))
        (when (get-buffer " *phonetics-other*")
          (kill-buffer " *phonetics-other*")))
      (should (equal spoken '((letter "a")))))))

(ert-deftest emacsvox-delayed-phonetics-excludes-other-character-speech ()
  "Off, typing/edit feedback, explicit phonetics and nonletters do not arm timers."
  (emacsvox-speak-tests--with-delayed-phonetics
    (emacsvox-speak-this-char ?a)
    (let ((emacsvox-aural-submission-occasion 'edit))
      (emacsvox-speak-char t))
    (emacsvox-speak-char)
    (should (equal (car spoken) '(phonetic "alpha")))
    (let ((emacsvox-aural-submission-occasion 'navigation))
      (dolist (position '(1 5 6 7))
        (goto-char position)
        (emacsvox-speak-char t))
      (goto-char 2)
      (put-text-property 2 3 'display "replacement")
      (emacsvox-speak-char t)
      (remove-text-properties 2 3 '(display nil))
      (emacsvox-delayed-phonetic-mode -1)
      (emacsvox-speak-char t))
    (should-not scheduled)))

(ert-deftest emacsvox-delayed-phonetics-validates-delay-and-cleans-up ()
  "Customize rejects invalid delays; changing delay and disabling release work."
  (emacsvox-speak-tests--with-delayed-phonetics
    (let ((emacsvox-aural-submission-occasion 'navigation))
      (emacsvox-speak-char t))
    (dolist (value '(0 -1 "one" 1.0e+INF 0.0e+NaN))
      (should-error (customize-set-variable 'emacsvox-delayed-phonetic-delay value)))
    (customize-set-variable 'emacsvox-delayed-phonetic-delay 2.0)
    (emacsvox-speak-tests--expire-phonetics (nth 2 (car scheduled)))
    (should (equal spoken '((letter "a"))))
    (emacsvox-delayed-phonetic-mode -1)
    (should-not (memq #'emacsvox--delayed-phonetic-cancel pre-command-hook))
    (dolist (function '(tts-speak tts-letter tts-dispatch tts-stop))
      (should-not (advice-member-p #'emacsvox--delayed-phonetic-cancel function)))))

(ert-deftest emacsvox-speak-rest-of-buffer-advances-after-playback ()
  "Tracked reading advances point and source only after each completion."
  (let ((tts-speaker-process 'speaker)
        (tts-program "windows-outloud")
        (next-identifier 0)
        submissions
        (stops 0))
    (unwind-protect
        (cl-letf
            (((symbol-function 'process-live-p) (lambda (_process) t))
             ((symbol-function 'tts-stop)
              (lambda (&optional _all) (cl-incf stops)))
             ((symbol-function 'emacsvox-icon) #'ignore)
             ((symbol-function 'tts-speak-tracked)
              (lambda (text callback)
                (let ((identifier (cl-incf next-identifier)))
                  (push (list identifier text callback) submissions)
                  identifier))))
          (with-temp-buffer
            (insert "First sentence.  Second sentence.")
            (goto-char (point-min))
            (emacsvox-speak-rest-of-buffer)
            (should (= stops 1))
            (should (= (length submissions) 1))
            (should
             (string-prefix-p "First sentence."
                              (nth 1 (car submissions))))
            (should (= (point) (point-min)))
            (pcase-let ((`(,identifier ,_text ,callback) (car submissions)))
              (funcall callback identifier 'completed))
            (should (= (length submissions) 2))
            (should
             (string-prefix-p "Second sentence."
                              (nth 1 (car submissions))))
            (should
             (= (point)
                (save-excursion
                  (goto-char (point-min))
                  (search-forward "Second")
                  (match-beginning 0))))
            (pcase-let ((`(,identifier ,_text ,callback) (car submissions)))
              (funcall callback identifier 'completed))
            (should-not emacsvox--tracked-reading-session)
            (should (= (point) (point-max)))
            (should-not
             (memq
              #'emacsvox--tracked-reading-pre-command pre-command-hook))))
      (emacsvox--tracked-reading-cancel))))

(ert-deftest emacsvox-speak-rest-of-buffer-skips-folded-passages ()
  "Folded source creates no playback requests and point follows visible speech."
  (let ((tts-speaker-process 'speaker) (tts-program "windows-outloud")
        (identifier 0) callback spoken)
    (unwind-protect
        (cl-letf (((symbol-function 'process-live-p) (lambda (_) t))
                  ((symbol-function 'tts-stop) #'ignore)
                  ((symbol-function 'emacsvox-icon) #'ignore)
                  ((symbol-function 'tts-speak-tracked)
                   (lambda (text completed)
                     (push (string-trim (emacsvox-aural--feedback-copy text t)) spoken)
                     (setq callback completed)
                     (cl-incf identifier))))
          (dolist (mode '(nil t 2))
            (with-temp-buffer
              (setq buffer-invisibility-spec '(folded) selective-display mode)
              (insert "Before." (if (eq mode t) "\r  " "\n"))
              (let ((start (point)))
                (dotimes (_ 140)
                  (insert "  Hidden sentence." (if (eq mode t) "  " "\n")))
                (when (eq mode t) (insert "\n"))
                (unless mode
                  (overlay-put (make-overlay start (point)) 'invisible 'folded)))
              (let ((visible (point)))
                (insert (propertize "After.\n" 'invisible 'inactive-category)
                        (propertize "Hidden tail." 'invisible 'folded))
                (goto-char (point-min))
                (setq spoken nil)
                (emacsvox-speak-rest-of-buffer)
                (funcall callback identifier 'completed)
                (should (= (point) visible))
                (funcall callback identifier 'completed)
                (should (equal (nreverse spoken) '("Before." "After.")))
                (should (= (point) (point-max)))
                (should-not emacsvox--tracked-reading-session)))))
      (emacsvox--tracked-reading-cancel))))

(ert-deftest emacsvox-speak-rest-of-buffer-interrupts-at-current-chunk ()
  "The next user command stops speech at the current chunk's source start."
  (let ((tts-speaker-process 'speaker)
        (tts-program "windows-outloud")
        (next-identifier 0)
        submissions
        (stops 0))
    (unwind-protect
        (cl-letf
            (((symbol-function 'process-live-p) (lambda (_process) t))
             ((symbol-function 'tts-stop)
              (lambda (&optional _all) (cl-incf stops)))
             ((symbol-function 'emacsvox-icon) #'ignore)
             ((symbol-function 'tts-speak-tracked)
              (lambda (text callback)
                (let ((identifier (cl-incf next-identifier)))
                  (push (list identifier text callback) submissions)
                  identifier))))
          (with-temp-buffer
            (insert "First sentence.  Second sentence.  Third sentence.")
            (goto-char (point-min))
            (emacsvox-speak-rest-of-buffer)
            (pcase-let ((`(,identifier ,_text ,callback) (car submissions)))
              (funcall callback identifier 'completed))
            (let* ((current (car submissions))
                   (stale-identifier (car current))
                   (stale-callback (nth 2 current))
                   (current-start (point))
                   (submission-count (length submissions)))
              (emacsvox--tracked-reading-pre-command)
              (should (= stops 2))
              (should-not emacsvox--tracked-reading-session)
              (should (= (point) current-start))
              (funcall stale-callback stale-identifier 'completed)
              (should (= (length submissions) submission-count))
              (should (= (point) current-start)))))
      (emacsvox--tracked-reading-cancel))))

(ert-deftest emacsvox-speak-rest-of-buffer-cancels-reported-interruption ()
  "A server cancellation never advances or strands tracked reading."
  (let ((tts-speaker-process 'speaker)
        (tts-program "windows-outloud")
        submission)
    (unwind-protect
        (cl-letf
            (((symbol-function 'process-live-p) (lambda (_process) t))
             ((symbol-function 'tts-stop) #'ignore)
             ((symbol-function 'emacsvox-icon) #'ignore)
             ((symbol-function 'tts-speak-tracked)
              (lambda (text callback)
                (setq submission (list text callback))
                1)))
          (with-temp-buffer
            (insert "First sentence. Second sentence.")
            (goto-char (point-min))
            (emacsvox-speak-rest-of-buffer)
            (let ((start (point)))
              (funcall (cadr submission) 1 'cancelled)
              (should-not emacsvox--tracked-reading-session)
              (should (= (point) start)))))
      (emacsvox--tracked-reading-cancel))))

(ert-deftest emacsvox-speak-rest-of-buffer-rejects-unsupported-server ()
  "Rest-of-buffer does not promise tracking on an incapable backend."
  (let ((tts-program "espeak")
        (tts-speaker-process nil))
    (with-temp-buffer
      (insert "Text")
      (should-error
       (emacsvox-speak-rest-of-buffer)
       :type 'user-error)
      (should-not emacsvox--tracked-reading-session))))

(ert-deftest emacsvox-speak-rest-of-buffer-bounds-long-chunks ()
  "Tracked reading caps a sentence without losing forward progress."
  (let ((tts-speaker-process 'speaker)
        (tts-program "windows-outloud")
        (emacsvox-tracked-reading-max-chars 24)
        submission)
    (unwind-protect
        (cl-letf
            (((symbol-function 'process-live-p) (lambda (_process) t))
             ((symbol-function 'tts-stop) #'ignore)
             ((symbol-function 'emacsvox-icon) #'ignore)
             ((symbol-function 'tts-speak-tracked)
              (lambda (text callback)
                (setq submission (list text callback))
                1)))
          (with-temp-buffer
            (insert
             "This sentence contains enough words to exceed the chunk limit.")
            (goto-char (point-min))
            (emacsvox-speak-rest-of-buffer)
            (should submission)
            (should (<= (length (car submission)) 24))
            (should (> (length (car submission)) 0))))
      (emacsvox--tracked-reading-cancel))))

(ert-deftest emacsvox-speak-document-tree-paragraphs ()
  (with-temp-buffer
    (text-mode)
    (insert "Prose\n\nRoot\n├── One\n└── Two\n\nMore prose")
    (goto-char (point-min))
    (forward-line 2)
    (let ((this-command 'next-line) (last-command 'next-line) spoken)
      (dotimes (_ 5)
        (emacsvox-speak-line-with-speaker (lambda (s) (push s spoken)))
        (forward-line 1))
      (should (equal (nreverse spoken)
                     '("Tree. Root" "Level 1. One" "Two" "End of tree. " "More prose"))))
    (goto-char (point-min))
    (search-forward "├")
    (beginning-of-line)
    (emacsvox-speak-line-with-speaker (lambda (s) (should (equal s "├── One"))) 1)))

(defun emacsvox-speak-test--render-reading (reader &rest args)
  "Return the speech chunks produced by calling READER with ARGS."
  (let ((tts-stop-immediately nil)
        (tts-handle-unicode nil)
        chunks)
    (cl-letf (((symbol-function 'tts--protocol-sync) #'ignore)
              ((symbol-function 'tts--protocol-dispatch) #'ignore)
              ((symbol-function 'tts--speak) #'tts--speak-transaction)
              ((symbol-function 'tts-audio-format)
               (lambda (start end)
                 (push (buffer-substring-no-properties start end) chunks))))
      (apply reader args))
    (apply #'concat (nreverse chunks))))

(ert-deftest emacsvox-speak-list-bullet-in-lines-regions-and-character-inspection ()
  (with-temp-buffer
    (let ((emacsvox-pronounce-table nil)
          (original "> > ● Bring forms\nStatus ● active\n● Second item\n●joined\n●  \n• Item"))
      (insert original)
      (goto-char (point-min))
      (should (string-suffix-p
               "bullet Bring forms"
               (emacsvox-speak-test--render-reading
                #'emacsvox-speak-line-with-speaker #'tts-speak)))
      (search-forward "●")
      (backward-char)
      (should (equal "black circle"
                     (emacsvox-speak-test--render-reading #'emacsvox-speak-char)))
      (should (equal "bullet" (emacsvox-speak-test--render-reading
                               #'emacsvox-speak-region (point) (1+ (point)))))
      (forward-line 1)
      (search-forward "●")
      (backward-char)
      (let ((spoken (emacsvox-speak-test--render-reading
                     #'emacsvox-speak-region (point) (point-max))))
        (dolist (piece '("● active" "bullet Second item" "●joined" "• Item"))
          (should (string-search piece spoken)))
        (should (= 3 (cl-count ?● spoken))))
      (goto-char (point-min))
      (setq emacsvox-pronounce-table (make-hash-table :test #'equal))
      (puthash "●" "my marker" emacsvox-pronounce-table)
      (should (string-suffix-p
               "my marker Bring forms"
               (emacsvox-speak-test--render-reading
                #'emacsvox-speak-line-with-speaker #'tts-speak)))
      (should (equal original (buffer-string)))
      (should-not (text-property-any (point-min) (point-max) 'emacsvox-list-bullet t)))))

(ert-deftest emacsvox-speak-navigation-graphical-list-bullet-in-wrapped-line ()
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (visual-line-mode 1)
      ;; Whichever column wraps, the next row starts with a mid-line circle.
      (insert "● First " (mapconcat #'identity (make-list 120 "●") " ") " End")
      (goto-char (point-min))
      (redisplay t)
      (let ((emacsvox-pronounce-table nil))
        (cl-letf (((symbol-function 'emacsvox-aural-submit)
                   (lambda (text &rest _) (tts-speak text))))
          (let ((first (emacsvox-speak-test--render-reading #'emacsvox-speak-visual-line)))
            (should (string-prefix-p "bullet First" first))
            (should (string-search "●" first)))
          (beginning-of-visual-line 2)
          (should (> (point) (pos-bol)))
          (let ((next (emacsvox-speak-test--render-reading #'emacsvox-speak-visual-line)))
            (should (string-prefix-p "●" (string-trim-left next)))
            (should-not (string-search "bullet" next))))))))

(ert-deftest emacsvox-reading-spelling-preserves-source-visibility ()
  (with-temp-buffer
    (insert "One hidden three")
    (let ((overlay (make-overlay 5 11)) spoken)
      (overlay-put overlay 'invisible t)
      (goto-char 5)
      (cl-letf (((symbol-function 'tts-speak) (lambda (text) (push text spoken))))
        (emacsvox-speak-spell-current-word)
        (should-not spoken)
        (move-overlay overlay 6 10)
        (emacsvox-speak-spell-current-word)
        (should (equal spoken '("h n ")))))))

(ert-deftest emacsvox-reading-number-boundary-and-named-symbols ()
  (with-temp-buffer
    (insert "line\n42 apples")
    (let ((display-line-numbers t) (voice-lock-mode nil) spoken)
      (emacsvox-speak-line-with-speaker (lambda (text) (setq spoken text)))
      (should (equal spoken "2 42 apples")))
    (let ((tts-punctuation-mode 'some) (emacsvox-emoji-naming-enabled t)
          (emacsvox-emoji-approved-sequences t))
      (dolist (symbol '("🌱" "→"))
        (should-not (emacsvox-speak--line-condition symbol))
        (let ((emacsvox-emoji-naming-enabled nil))
          (should (eq (emacsvox-speak--line-condition symbol) 'unspeakable))))
      (should (eq (emacsvox-speak--line-condition "===") 'separator)))))

(ert-deftest emacsvox-reading-bare-minus-matches-negative-one ()
  (dolist (reader '(emacsvox-speak-line emacsvox-speak-word emacsvox-speak-sentence
                    emacsvox-speak-paragraph emacsvox-speak-page emacsvox-speak-sexp
                    emacsvox-speak-buffer))
    (let (readings)
      (dolist (current-prefix-arg '(- -1))
        (with-temp-buffer
          (insert "left middle right")
          (goto-char 9)
          (cl-letf (((symbol-function 'emacsvox-icon) #'ignore)
                    ((symbol-function 'tts-stop) #'ignore)
                    ((symbol-function 'tts-speak) (lambda (text) (push text readings))))
            (call-interactively reader))))
      (should (= (length readings) 2))
      (should (equal (car readings) (cadr readings))))))

(ert-deftest emacsvox-reading-face-ranges-include-outer-and-narrowed-runs ()
  (with-temp-buffer
    (let (spoken)
      (cl-letf (((symbol-function 'tts-speak) (lambda (text) (setq spoken text))))
        (should-not (emacsvox-speak-range))
        (insert (propertize "one" 'face 'bold) (propertize "two" 'face 'italic)
                (propertize "end" 'face 'bold))
        (dolist (case '((1 "one") (4 "two") (7 "end") (10 "end")))
          (goto-char (car case))
          (should (equal (emacsvox-speak-range) (cadr case)))
          (should (equal spoken (cadr case))))
        (narrow-to-region 5 7)
        (should (equal (emacsvox-speak-range) "wo"))))))

(ert-deftest emacsvox-character-review-distinguishes-boundaries-from-null ()
  "A real null character and the two buffer limits are distinct."
  (require 'emacsvox-advice)
  (with-temp-buffer
    (let (spoken)
      (cl-letf (((symbol-function 'tts-speak)
                 (lambda (text) (push text spoken)))
                ((symbol-function 'tts-stop) #'ignore))
        (call-interactively #'emacsvox-speak-char)
        (call-interactively #'emacsvox-speak-preceding-char)
        (insert "x\0y")
        (narrow-to-region 2 3)
        (goto-char 2)
        (call-interactively #'emacsvox-speak-preceding-char)
        (call-interactively #'emacsvox-speak-char)
        (call-interactively #'forward-char)
        (call-interactively #'emacsvox-speak-preceding-char)
        (should (equal (nreverse spoken)
                       (list "End of buffer" "Beginning of buffer"
                             "Beginning of buffer" (tts-char-to-speech 0)
                             "End of buffer" (tts-char-to-speech 0))))))))

(ert-deftest emacsvox-character-name-interactively-reads-the-visible-character ()
  "M-x can name a character safely and still accepts an explicit Lisp argument."
  (with-temp-buffer
    (insert "AB")
    (put-text-property 2 3 'eww-form '(:type "password"))
    (goto-char 1)
    (let (spoken)
      (cl-letf (((symbol-function 'tts-speak)
                 (lambda (text) (push text spoken))))
        (call-interactively #'emacsvox-speak-char-name)
        (goto-char 2)
        (call-interactively #'emacsvox-speak-char-name)
        (goto-char 3)
        (call-interactively #'emacsvox-speak-char-name)
        (emacsvox-speak-char-name ?C))
      (should (equal (nreverse spoken)
                     (list (tts-unicode-name-for-char ?A) "dot"
                           "End of buffer" (tts-unicode-name-for-char ?C)))))))

(ert-deftest emacsvox-character-hidden-review-skips-source-and-display ()
  "Hidden text must not reach character, phonetic or display speech."
  (require 'emacsvox-advice)
  (dolist (kind '(hidden folded password inactive))
    (emacsvox-speak-tests--with-delayed-phonetics
      (let ((overlay (make-overlay 2 3)) icons)
        (setq-local buffer-invisibility-spec '((fold . t)))
        (pcase kind
          ('hidden (overlay-put overlay 'invisible 'fold)
                   (overlay-put overlay 'display "private display")
                   (overlay-put overlay 'auditory-icon 'task-done))
          ('folded (put-text-property 2 3 'invisible 'fold))
          ('password (put-text-property 2 3 'eww-form '(:type "password")))
          ('inactive (overlay-put overlay 'invisible 'unused)))
        (goto-char 1)
        (cl-letf (((symbol-function 'emacsvox-icon)
                   (lambda (icon) (push icon icons))))
          (call-interactively #'forward-char)
          (unless (eq kind 'inactive)
            (call-interactively #'emacsvox-speak-char)
            (call-interactively #'emacsvox-speak-char-name)
            (goto-char 3)
            (call-interactively #'emacsvox-speak-preceding-char)))
        (should-not icons)
        (if (eq kind 'inactive)
            (should (equal spoken '((letter "a"))))
          (should-not scheduled)
          (should (equal spoken
                         (make-list 4 (list 'phonetic
                                            (if (eq kind 'password)
                                                "dot" "Hidden text"))))))))))

(ert-deftest emacsvox-delayed-phonetics-rechecks-visibility-and-passwords ()
  "A new fold or password mask cancels the pending letter.  A mark redacts it."
  (dolist (property '(invisible secret eww-form))
    (emacsvox-speak-tests--with-delayed-phonetics
      (let ((emacsvox-aural-submission-occasion 'navigation))
        (emacsvox-speak-char t))
      (put-text-property 2 3 property (if (eq property 'eww-form)
                                          '(:type "password") t))
      (emacsvox-speak-tests--expire-phonetics (nth 2 (car scheduled)))
      (if (eq property 'secret)
          (progn
            (should (equal spoken '((phonetic "alpha") (letter "a"))))
            (should (equal (emacsvox-aural--history-string (cadar spoken)) "hidden password")))
        (should (equal spoken '((letter "a"))))))))

(ert-deftest emacsvox-character-deleting-hidden-text-omits-its-value ()
  "Deleting a hidden character must not feed its value to the letter path."
  (require 'emacsvox-advice)
  (dolist (command '(delete-char delete-backward-char))
    (with-temp-buffer
      (insert "aZb")
      (overlay-put (make-overlay 2 3) 'invisible t)
      (goto-char (if (eq command 'delete-char) 2 3))
      (let (announcements)
        (cl-letf (((symbol-function 'tts-letter)
                   (lambda (text) (push text announcements)))
                  ((symbol-function 'tts--speak)
                   (lambda (text)
                     (push (list text (plist-get emacsvox-aural-submission-facts
                                                 :edit-operation))
                           announcements))))
          (call-interactively command))
        (should (equal (buffer-string) "ab"))
        (should (equal announcements '(("Deleted hidden text" deletion))))))))

(ert-deftest emacsvox-speak-navigation-graphical-skip-hidden-characters ()
  "Read where the command loop placed point after crossing invisible text."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-advice)
  (dolist (test '(("C-f" 1 7 "Q") ("C-b" 7 1 "a")
                  ("<right>" 1 7 "Q") ("<left>" 7 1 "a")
                  ("C-f C-b" 1 1 "a") ("C-f C-f" 1 8 "End of buffer")
                  ("C-f" 1 2 "Hidden text" folded)
                  ("C-b" 7 2 "Hidden text" folded)))
    (pcase-let ((`(,keys ,start ,finish ,response . ,folded) test))
      (save-window-excursion
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (insert "aZebraQ")
          (when folded (setq-local buffer-invisibility-spec '((fold . t))))
          (overlay-put (make-overlay 2 7) 'invisible (if folded 'fold t))
          (goto-char start)
          (redisplay t)
          (let ((emacsvox-delayed-phonetic-mode nil) speech)
            (cl-letf (((symbol-function 'tts-letter)
                       (lambda (text) (push text speech)))
                      ((symbol-function 'tts-speak)
                       (lambda (text) (push text speech)))
                      ((symbol-function 'tts-stop) #'ignore))
              (execute-kbd-macro (kbd keys))
              (sleep-for 0.02))
            (should (= (point) finish))
            (should (equal speech (list response)))))))))

(ert-deftest emacsvox-speak-navigation-graphical-cancel-adjusted-reviews ()
  "A deferred character cannot follow a different command, edit or window."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-advice)
  (dolist (change '(command speech edit window))
    (save-window-excursion
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (insert "aZebraQ")
        (overlay-put (make-overlay 2 7) 'invisible t)
        (goto-char 1)
        (use-local-map (make-sparse-keymap))
        (local-set-key (kbd "<f8>") (lambda () (interactive)))
        (redisplay t)
        (let ((hooks (copy-sequence (default-value 'pre-command-hook)))
              (emacsvox-aural--submission-sequence 0) speech)
          (cl-letf (((symbol-function 'tts-letter)
                     (lambda (text) (push text speech)))
                    ((symbol-function 'tts-speak)
                     (lambda (text) (push text speech)))
                    ((symbol-function 'tts-stop) #'ignore))
            (execute-kbd-macro (kbd "C-f"))
            (pcase change
              ('command (execute-kbd-macro (kbd "<f8>")))
              ('speech (cl-incf emacsvox-aural--submission-sequence))
              ('edit (insert "x"))
              ('window (switch-to-buffer (other-buffer))))
            (sleep-for 0.02))
          (should-not speech)
          (should (equal hooks (default-value 'pre-command-hook))))))))

(defun emacsvox-speak-test--queued-text (function &rest args)
  "Run FUNCTION with ARGS and return the text queued for the speaker."
  (let* ((tts-speaker-process (make-pipe-process :name "read passage" :noquery t))
         (tts-notify-process tts-speaker-process)
         (tts-program "log-null")
         (tts-quiet nil)
         (emacsvox-use-icons nil)
         packets)
    (unwind-protect
        (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                  ((symbol-function 'tts--protocol-queue-text)
                   (lambda (text) (push (substring-no-properties text) packets))))
          (apply function args)
          (emacsvox-aural-flush-pending-deliveries tts-speaker-process)
          (apply #'concat (nreverse packets)))
      (delete-process tts-speaker-process))))

(ert-deftest emacsvox-speak-navigation-graphical-long-reading-respects-both-ends ()
  "A windowful of a large selection stays inside it in both directions."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "Outside before. ")
      (let ((start (point)) end)
        (insert "Selected passage.\n")
        (dotimes (_ 2200) (insert "Please return tomorrow.\n"))
        (setq end (point))
        (insert "Unrelated after.\n")
        (should (> (- end start) ems--large-text-size))
        (dolist (case '((emacsvox-speak-region end nil "Selected passage")
                        (emacsvox-speak-region start nil "Selected passage")
                        (emacsvox-speak-buffer start 1 "Selected passage")
                        (emacsvox-speak-buffer end -1 "Outside before")))
          (ert-info ((format "Reading %S" case))
            (let ((this-command (car case))
                  (current-prefix-arg (nth 2 case))
                  (from (if (eq (cadr case) 'end) end start))
                  (to (if (eq (cadr case) 'end) start end))
                  (emacsvox-aural-presentation-history nil))
              (goto-char from)
              (set-mark to)
              (activate-mark)
              (redisplay t)
              (let ((spoken (emacsvox-speak-test--queued-text #'call-interactively this-command)))
                (should (string-prefix-p (nth 3 case) spoken))
                (should (string-search "Please return" spoken))
                (should-not (string-search "Unrelated" spoken))
                (should (< (length spoken) (- end start))))
              (should (= (point) from))
              (should (= (mark) to))
              (should mark-active))))))))

(ert-deftest emacsvox-speak-navigation-graphical-windowful-ends-mid-line ()
  "At the size threshold, do not read adjacent words on the same line."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "Before selected words after")
      (narrow-to-region 3 (- (point-max) 2))
      (goto-char (point-min))
      (search-forward "selected words")
      (let ((start (match-beginning 0)) (end (point))
            (ems--large-text-size (length "selected words"))
            (emacsvox-aural-presentation-history nil))
        (redisplay t)
        (should (equal (emacsvox-speak-test--queued-text #'emacsvox-speak-region end start)
                       "selected words"))
        (should (= (point) end))
        (should (= (point-min) 3))
        (should (= (point-max) (+ end 4)))))))

(ert-deftest emacsvox-speak-navigation-graphical-long-other-buffer ()
  "Read from the requested buffer's point without replacing a visible window."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "Unrelated active words.")
      (let ((visible (current-buffer)) (here (point)) (other (split-window-below))
            (emacsvox-aural-presentation-history nil))
        (with-temp-buffer
          (dotimes (_ 2200) (insert "Previous paragraph.\n"))
          (let ((start (point)) (source (current-buffer)))
            (insert "Start here.\n")
            (dotimes (_ (+ 3 (window-body-height))) (insert "More from this file.\n"))
            (insert "Following screen.")
            (goto-char start)
            (with-current-buffer visible
              (let ((spoken (emacsvox-speak-test--queued-text
                             #'emacsvox-speak-other-buffer source)))
                (should (string-prefix-p "Start here." spoken))
                (should (string-search "More from" spoken))
                (should-not (string-search "Unrelated" spoken))
                (should-not (string-search "Following screen" spoken)))
              (should (eq (current-buffer) visible))
              (should (= (point) here)))
            (should (= (point) start))))
        (should (eq (window-buffer) visible))
        (should (window-live-p other))))))

(ert-deftest emacsvox-speak-passage-keeps-emphasis-in-one-history-entry ()
  "A word in a different voice must not split a single reading into rows."
  (require 'emacsvox-aural-recent-feedback)
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (emacs-lisp-mode)
      (insert "(First Strong text)\n")
      (font-lock-ensure)
      (put-text-property 8 14 'personality 'voice-animate)
      (setq-local transient-mark-mode nil)
      (dolist (reader '(emacsvox-speak-sentence emacsvox-speak-paragraph
                        emacsvox-speak-page emacsvox-speak-region emacsvox-speak-buffer))
        (goto-char (point-min))
        (set-mark (point-max))
        (let* ((emacsvox-aural-presentation-history nil)
               (emacsvox-aural-presentation-history-limit 2)
               (text (emacsvox-speak-test--queued-text #'call-interactively reader)))
          (ert-info ((symbol-name reader))
            (should (equal (string-trim text) "(First Strong text)"))
            (should (length= emacsvox-aural-presentation-history 1))
            (let* ((record (car emacsvox-aural-presentation-history))
                   (runs (emacsvox-aural-presentation-record-runs record))
                   (plan (car (should (cl-find "Strong" runs :key #'cadr :test #'equal))))
                   (context (emacsvox-aural-concrete-plan-context plan)))
              (should (equal (emacsvox-aural-recent-feedback--content record)
                             "(First Strong text)"))
              (should (eq (plist-get context :module) 'core))
              (should (eq (plist-get context :occasion) 'continuous))
              (should (eq (emacsvox-aural-concrete-content-voice-request
                           (emacsvox-aural-concrete-plan-content plan))
                          'animate)))))))))

(ert-deftest emacsvox-speak-passage-preserves-inferred-source-objects ()
  "Distinct heading levels keep their own identity within one reading."
  (with-temp-buffer
    (let ((emacsvox-aural-presentation-history nil)
          (emacsvox-aural-presentation-history-limit 8)
          (emacsvox-aural-module 'org))
      (insert (propertize "First" emacsvox-aural-facts-property '(:role heading :level 1))
              "\n"
              (propertize "Second" emacsvox-aural-facts-property '(:role heading :level 2)))
      (emacsvox-speak-test--queued-text #'emacsvox-speak-region (point-min) (point-max))
      (should (length= emacsvox-aural-presentation-history 1))
      (let* ((runs (emacsvox-aural-presentation-record-runs
                    (car emacsvox-aural-presentation-history)))
             (headings (cl-loop for (plan) in runs
                                when (eq (plist-get (emacsvox-aural-concrete-plan-facts plan)
                                                    :role) 'heading)
                                collect plan)))
        (should (equal (mapcar (lambda (plan)
                                (plist-get (emacsvox-aural-concrete-plan-facts plan) :level))
                              headings)
                       '(1 2)))
        (should-not (equal (emacsvox-aural-concrete-plan-object-id (car headings))
                           (emacsvox-aural-concrete-plan-object-id (cadr headings))))
        (dolist (plan headings)
          (should (eq (plist-get (emacsvox-aural-concrete-plan-context plan) :module)
                      'org)))))))

(ert-deftest emacsvox-speak-navigation-passage-starts-after-the-stop ()
  "Keep each movement cue with its reading on a single speech connection."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (emacs-lisp-mode)
      (let* ((tts-speaker-process (make-pipe-process :name "movement" :noquery t))
             (tts-notify-process tts-speaker-process)
             (tts-program "log-null") (tts-quiet nil) (tts-stop-immediately t)
             (emacsvox-speak-messages nil) (emacsvox-play-program nil)
             (emacsvox-aural--pending-deliveries (make-hash-table :test #'equal)))
        (unwind-protect
            (dolist (sample '((forward-sentence "One.  Second.  Last." nil)
                              (forward-paragraph "One.\n\nSecond.\n\nLast." paragraph)
                              (backward-paragraph "One.\n\nSecond." paragraph)
                              (forward-page "One.\n\fSecond.\n\fLast." scroll)
                              (backward-page "One.\n\fSecond." scroll)
                              (forward-sexp "(Second) (last)" large-movement)
                              (backward-sexp "(first) (Second)" large-movement)))
              (pcase-let ((`(,command ,text ,cue) sample))
                (dolist (emacsvox-use-icons '(t nil))
                  (erase-buffer)
                  (insert text)
                  (unless (memq command '(backward-paragraph backward-page backward-sexp))
                    (goto-char (point-min)))
                  (let ((this-command command) (real-this-command command)
                        (emacsvox-aural-presentation-history nil)
                        events plans)
                    (let ((emacsvox-aural-plan-presented-hook
                           (list (lambda (plan) (push plan plans)))))
                      (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                                ((symbol-function 'process-send-string)
                                 (lambda (process packet)
                                   (when (eq process tts-speaker-process)
                                     (dolist (line (split-string packet "\n" t))
                                       (cond ((equal line "s") (push 'stop events))
                                             ((string-match "^[ap] .*?/\\([^/]+\\)\\.ogg" line)
                                              (push (intern (match-string 1 line)) events))
                                             ((string-match-p "^q .*Second" line)
                                              (push 'words events))))))))
                        (call-interactively command)
                        (emacsvox-aural-flush-pending-deliveries tts-speaker-process)))
                    (ert-info ((format "%s with icons %S" command emacsvox-use-icons))
                      (should (equal (nreverse events)
                                     (append '(stop) (and cue emacsvox-use-icons (list cue))
                                             '(words))))
                      (should plans)
                      (dolist (plan plans)
                        (should (eq 'navigation
                                    (plist-get (emacsvox-aural-concrete-plan-context plan)
                                               :occasion)))))))))
          (delete-process tts-speaker-process))))))

(ert-deftest emacsvox-speak-passage-sounds-follow-the-stop ()
  "Read with one ordered sound, including when a command preserves speech."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (emacs-lisp-mode)
      (insert "(First " (propertize "Strong" 'personality 'voice-animate) " text)")
      (let* ((tts-speaker-process (make-pipe-process :name "read cue" :noquery t))
             (tts-notify-process tts-speaker-process)
             (tts-program "log-null") (tts-quiet nil) (emacsvox-play-program nil)
             (emacsvox-aural-presentation-history-limit 8)
             (send (symbol-function 'process-send-string)))
        (unwind-protect
            (dolist (item '((emacsvox-speak-sexp select-object)
                            (emacsvox-speak-windowful scroll)
                            (emacsvox-speak-windowful scroll folded)
                            (emacsvox-speak-overlay-properties left before-string)
                            (emacsvox-speak-overlay-properties right after-string)
                            (emacsvox-speak-overlay-properties more display)))
              (goto-char (point-min))
              (pcase (nth 2 item)
                ('folded
                 (insert "Folded")
                 (overlay-put (make-overlay (point-min) (point)) 'invisible t))
                ((and property (or 'before-string 'after-string 'display))
                 (remove-overlays)
                 (overlay-put (make-overlay 1 2) property "First")))
              (dolist (tts-stop-immediately '(t nil))
                (dolist (emacsvox-use-icons '(t nil))
                  (goto-char (point-min))
                  (let ((emacsvox-aural-presentation-history nil) events)
                    (cl-letf (((symbol-function 'tts-voice-reset-code) (lambda () ""))
                              ((symbol-function 'process-send-string)
                               (lambda (process packet)
                                 (when (eq process tts-speaker-process)
                                   (dolist (line (split-string packet "\n" t))
                                     (cond ((equal line "s") (push 'stop events))
                                           ((string-match "^[ap] .*?/\\([^/]+\\)\\.ogg" line)
                                            (push (intern (match-string 1 line)) events))
                                           ((string-match-p "^q .*Folded" line)
                                            (push 'folded events))
                                           ((string-match-p "^q .*First" line)
                                            (push 'words events)))))
                                 (funcall send process packet))))
                      (call-interactively (car item))
                      (emacsvox-aural-flush-pending-deliveries tts-speaker-process))
                    (ert-info ((symbol-name (car item)))
                      (should (equal (nreverse events)
                                     (append (and tts-stop-immediately '(stop))
                                             (and emacsvox-use-icons (list (cadr item)))
                                             '(words))))
                      (should (length= emacsvox-aural-presentation-history 1)))))))
          (delete-process tts-speaker-process))))))

(ert-deftest emacsvox-speak-passage-voices-stay-on-the-reading-copy ()
  "Reading a fragment cannot move point or disable later paragraph emphasis."
  (with-temp-buffer
    (insert "Opening.\n\nParagraph words.\n\nFurther text.")
    (let ((end (point-max)) (emacsvox-speak-paragraph-personality 'voice-animate))
      (set-buffer-modified-p nil)
      (should (equal (emacsvox-speak-region-content 5 1) "Open"))
      (should (= (point) end))
      (dolist (word '("Paragraph" "Added"))
        (when (equal word "Added")
          (insert "\n\nAdded later.")
          (set-buffer-modified-p nil))
        (let* ((text (emacsvox-speak-region-content (point-max) (point-min)))
               (index (string-search word text)))
          (should (eq (get-text-property index 'personality text) 'voice-animate))
          (should-not (get-text-property (+ (point-min) index) 'personality))
          (should-not (buffer-modified-p)))))))

(ert-deftest emacsvox-speak-passage-voices-preserve-silence-and-emphasis ()
  "Paragraph emphasis respects explicit voices and faces within the first word."
  (with-temp-buffer
    (insert "Starting here.\n\nTest" (propertize "Sample" 'personality 'inaudible)
            " phrase.\n\n" (propertize "Bold" 'face 'bold) " text.\n\nMore.")
    (let ((emacsvox-speak-paragraph-personality 'voice-animate)
          (emacsvox-aural-presentation-history-limit 12) (voice-lock-mode t)
          (original (buffer-string)))
      (set-buffer-modified-p nil)
      (dolist (reader '(emacsvox-speak-region emacsvox-speak-buffer))
        (let* ((emacsvox-aural-presentation-history nil)
               (text (apply #'emacsvox-speak-test--queued-text reader
                            (when (eq reader 'emacsvox-speak-region)
                              (list (point-min) (point-max)))))
               (runs (emacsvox-aural-presentation-record-runs
                      (car emacsvox-aural-presentation-history))))
          (should-not (string-search "Sample" text))
          (should (string-search "Test phrase." text))
          (dolist (entry '(("Test" animate) ("Bold" bolden) ("More." animate)))
            (let ((plan (car (should (cl-find (car entry) runs :key #'cadr :test #'equal)))))
              (should (eq (emacsvox-aural-concrete-content-voice-request
                           (emacsvox-aural-concrete-plan-content plan))
                          (cadr entry)))))
          (should (equal-including-properties original (buffer-string)))
          (should-not (buffer-modified-p))))
      ;; Explicit annotation still marks the source for subsequent line reading.
      (emacsvox-speak-voice-annotate-paragraphs)
      (goto-char (point-min))
      (search-forward "Test")
      (should (eq (get-text-property (1- (point)) 'personality) 'voice-animate))
      (should (eq (get-text-property (point) 'personality) 'inaudible))
      (should-not (string-search "Sample"
                                 (emacsvox-speak-test--queued-text #'emacsvox-speak-line)))
      (should-not (buffer-modified-p)))))

(ert-deftest emacsvox-speak-navigation-graphical-selected-text-respects-local-silence ()
  "Drawing a selection should not revive a muted face or personality."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (dolist (property '(face personality))
      (with-temp-buffer
        (switch-to-buffer (current-buffer))
        (text-mode)
        (insert "First Sample words.")
        (font-lock-ensure)
        (put-text-property 7 13 property (if (eq property 'face) 'bold 'voice-animate))
        (goto-char 7)
        (let ((emacsvox-aural-presentation-history nil)
              (emacsvox-aural-presentation-history-limit 10)
              (transient-mark-mode t)
              (voice-lock-mode t))
          (emacsvox-speak-test--queued-text
           #'call-interactively #'voice-setup-toggle-silence-personality)
          (should-not (string-search "Sample"
                                     (emacsvox-speak-test--queued-text #'emacsvox-speak-line)))
          ;; An unvoiced overlay can be stronger than the region face.
          (when (eq property 'face)
            (let ((overlay (make-overlay 7 13)))
              (should-not (tts-get-voice-for-face 'cursor))
              (overlay-put overlay 'priority 15)
              (overlay-put overlay 'face 'cursor)))
          (goto-char (point-min))
          (set-mark (point-max))
          (activate-mark)
          (redisplay t)
          (should (eq (get-char-property (point-min) 'face) 'region))
          (let* ((spoken (emacsvox-speak-test--queued-text
                          #'call-interactively #'emacsvox-speak-region))
                 (record (car emacsvox-aural-presentation-history))
                 (plan (caar (emacsvox-aural-presentation-record-runs record))))
            (should (string-match-p (rx "First" (+ space) "words.") spoken))
            (should-not (string-search "Sample" spoken))
            (should (eq (emacsvox-aural-concrete-content-voice-request
                         (emacsvox-aural-concrete-plan-content plan))
                        'brighten)))
          (deactivate-mark t)
          (redisplay t)
          (goto-char 7)
          (emacsvox-speak-test--queued-text
           #'call-interactively #'voice-setup-toggle-silence-personality)
          (should (string-search "Sample"
                                 (emacsvox-speak-test--queued-text #'emacsvox-speak-line))))))))

(ert-deftest emacsvox-speak-navigation-graphical-copy-does-not-carry-selection-voice ()
  "Copy and cut retain source emphasis without transferring selection highlighting."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (dolist (command '(kill-ring-save kill-region))
      (let ((kill-ring nil) (kill-ring-yank-pointer nil)
            (transient-mark-mode t) (copy-region-blink-delay 0)
            (select-enable-clipboard nil) (select-enable-primary nil)
            (interprogram-cut-function nil) (interprogram-paste-function nil)
            (emacsvox-aural-presentation-history nil) (last-command nil))
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (text-mode)
          (voice-lock-mode 1)
          (insert "First " (propertize "Sample" 'personality 'inaudible)
                  " " (propertize "words." 'personality 'voice-animate))
          (goto-char (point-min))
          (set-mark (point-max))
          (activate-mark)
          (redisplay t)
          (should (eq (get-char-property (point-min) 'face) 'region))
          (emacsvox-speak-test--queued-text #'call-interactively command)
          (should (equal (car kill-ring) "First Sample words."))
          (should (eq (get-text-property 6 'personality (car kill-ring)) 'inaudible))
          (should-not (string-search "Sample"
                                     (emacsvox-speak-test--queued-text
                                      #'call-interactively #'emacsvox-speak-current-kill))))
        (with-temp-buffer
          (switch-to-buffer (current-buffer))
          (text-mode)
          (voice-lock-mode 1)
          (emacsvox-speak-test--queued-text #'call-interactively #'yank)
          (deactivate-mark t)
          (redisplay t)
          (goto-char (point-min))
          (should (equal (buffer-string) "First Sample words."))
          (should-not (get-text-property (point) 'personality))
          (should (eq (get-text-property 7 'personality) 'inaudible))
          (should (eq (get-text-property 14 'personality) 'voice-animate))
          (should (string-match-p
                   (rx "First" (+ space) "words.")
                   (emacsvox-speak-test--queued-text #'emacsvox-speak-line))))))))

(ert-deftest emacsvox-speak-overlay-image-protects-data-and-keeps-percent ()
  "Inspect display data literally without printing a protected string."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (insert "Picture")
      (goto-char (point-min))
      (let ((overlay (make-overlay 1 2))
            (emacsvox-speak-messages nil)
            (message-log-max 1000)
            (inhibit-message nil)
            (start (with-current-buffer "*Messages*" (point-max-marker))))
        (overlay-put overlay 'display
                     (list 'image :type 'svg :data (propertize "Ginger" 'secret t)))
        (should (equal (call-interactively #'emacsvox-speak-overlay-properties)
                       "Hidden text"))
        (overlay-put overlay 'display '(image :type png :file "50%.png"))
        (should (equal (call-interactively #'emacsvox-speak-overlay-properties)
                       "(image :type png :file \"50%.png\")"))
        (with-current-buffer "*Messages*"
          (let ((log (buffer-substring-no-properties start (point-max))))
            (should-not (string-search "Ginger" log))
            (should (string-search "50%.png" log))))))))

(ert-deftest emacsvox-speak-overlay-bookmark-identifies-the-fringe-symbol ()
  "Read a real bookmark on inspection and omit its drawing character on a line."
  (with-temp-buffer
    (insert "Example\n")
    (goto-char 1)
    (let* ((buffer-file-name (make-temp-file "bookmark-line-"))
           (bookmark-default-file (concat buffer-file-name ".bookmarks"))
           (bookmark-alist nil)
           (bookmark-save-flag nil)
           (bookmark-fringe-mark t)
           (bookmark-use-annotations nil))
      (unwind-protect
          (progn
            (bookmark-set "Position")
            (should (eq 'bookmark (get-char-property (point) 'category)))
            (should (equal (emacsvox-speak-test--queued-text #'emacsvox-speak-overlay-properties)
                           "Bookmark"))
            (should (string-empty-p (ems--display-props-get)))
            (should (equal (emacsvox-speak-test--queued-text #'emacsvox-speak-line) "Example"))
            (overlay-put (car (overlays-at 1)) 'before-string "x")
            (should (equal (emacsvox-speak-test--queued-text #'emacsvox-speak-overlay-properties)
                           "x"))
            (should (equal (ems--display-props-get) "x")))
        (delete-file buffer-file-name)))))

(ert-deftest emacsvox-speak-overlay-inspection-has-one-source ()
  "Keep the source and the voices of each part in a single inspection."
  (with-temp-buffer
    (insert "Original")
    (goto-char (point-min))
    (let ((overlay (make-overlay 1 2))
          (emacsvox-aural-module 'core) (voice-lock-mode t)
          (emacsvox-aural-presentation-history nil))
      (overlay-put overlay 'before-string "Before ")
      (overlay-put overlay 'display (propertize "Label" 'personality 'voice-animate))
      (overlay-put overlay 'after-string " After")
      (should (equal (emacsvox-speak-test--queued-text #'emacsvox-speak-overlay-properties)
                     "Before Label After"))
      (should (length= emacsvox-aural-presentation-history 1))
      (let* ((record (car emacsvox-aural-presentation-history))
             (runs (emacsvox-aural-presentation-record-runs record))
             (plan (car (should (cl-find "Label" runs :key #'cadr :test #'equal))))
             (context (emacsvox-aural-concrete-plan-context plan)))
        (should (eq (plist-get context :occasion) 'inspection))
        (should (eq (plist-get context :module) 'core))
        (should (eq (emacsvox-aural-concrete-content-voice-request
                     (emacsvox-aural-concrete-plan-content plan))
                    'animate))))))

(ert-deftest emacsvox-speak-navigation-graphical-large-read-keeps-the-layout ()
  "Size the fallback to the reading window without rearranging either view."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (delete-other-windows)
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (let* ((other (split-window-below))
             (height (window-body-height))
             ;; Even the shorter range must exceed the limit on a small frame.
             (ems--large-text-size (* height (length "Row000.\n")))
             (emacsvox-aural-presentation-history nil))
        (dotimes (i (* height 5)) (insert (format "Row%03d.\n" i)))
        (set-window-start other (point-min))
        (set-window-point other (point-min))
        (dolist (spec '((emacsvox-speak-region nil) (emacsvox-speak-buffer -1)
                        (emacsvox-speak-buffer 1) (emacsvox-speak-buffer nil)))
          (ert-info ((format "%S" spec))
            (goto-char (point-min))
            (forward-line (* 3 height))
            (set-mark (point-min))
            (activate-mark)
            (redisplay t)
            (let* ((start (window-start))
                   (here (point))
                   (current-prefix-arg (cadr spec))
                   (first (if (or (eq (car spec) 'emacsvox-speak-region)
                                  (eq (cadr spec) -1)) 0 (* 3 height)))
                   (text (emacsvox-speak-test--queued-text #'call-interactively (car spec))))
              (redisplay t)
              (should (window-live-p other))
              (should (= (window-body-height) height))
              (should (= (window-start) start))
              (should (= (window-start other) (point-min)))
              (should (= (window-point other) (point-min)))
              (should (= here (point)))
              (should (and mark-active (= (mark) (point-min))))
              (should (string-prefix-p (format "Row%03d" first) text))
              (should (string-search (format "Row%03d" (+ first height -1)) text))
              (should-not (string-search (format "Row%03d" (+ first height)) text)))))))))

(ert-deftest emacsvox-speak-navigation-graphical-selected-text-keeps-emphasis ()
  "The selection voice fills unvoiced spans without replacing other voices."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (text-mode)
      (insert "Ordinary strong marked tail.")
      (font-lock-ensure)
      (put-text-property 10 16 'face 'bold)
      (put-text-property 17 23 'personality 'voice-animate)
      (goto-char (point-min))
      (set-buffer-modified-p nil)
      (let ((voice-lock-mode t)
            (transient-mark-mode t)
            (emacsvox-aural-presentation-history nil)
            (emacsvox-aural-presentation-history-limit 8))
        (set-mark (point-max))
        (activate-mark)
        (redisplay t)
        (should (eq (get-char-property 12 'face) 'region))
        (should (string-search "Ordinary strong marked tail."
                               (emacsvox-speak-test--queued-text
                                #'call-interactively #'emacsvox-speak-region)))
        (let ((runs (emacsvox-aural-presentation-record-runs
                     (emacsvox-aural-last-presentation))))
          (dolist (pair '(("Ordinary" brighten) ("strong" bolden)
                          ("marked" animate) ("tail." brighten)))
            (ert-info ((car pair))
              (let* ((run (cl-find-if (lambda (row) (string-search (car pair) (cadr row)))
                                      runs))
                     (content (emacsvox-aural-concrete-plan-content (car (should run)))))
                (should (eq (emacsvox-aural-concrete-content-voice-request content)
                            (cadr pair)))))))
        (let ((emacsvox-aural-suppressed-personalities (make-hash-table :test #'equal)))
          (puthash (tts-get-voice-for-face 'region) t emacsvox-aural-suppressed-personalities)
          (should (string-empty-p
                   (emacsvox-speak-test--queued-text
                    #'call-interactively #'emacsvox-speak-region))))
        (should (eq (get-text-property 17 'personality) 'voice-animate))
        (should-not (buffer-modified-p))))))

(provide 'emacsvox-speak-tests)
;;; emacsvox-speak-tests.el ends here

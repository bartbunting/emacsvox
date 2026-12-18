;;; emacsvox-spelling-tests.el --- Spelling presentation tests -*- lexical-binding: t; -*-
(require 'ert)
(require 'emacsvox-preamble)
(require 'emacsvox-spelling)
(require 'emacsvox-aural-transport-tests)
(require 'emacsvox-aural-menu-tests)
(require 'omnivox-rich-tone-tests)

(ert-deftest emacsvox-spelling-combinations-reach-word-position ()
  "Every combination keeps speech and anchors only selected cues at the word."
  (dolist (voice '(nil t))
    (dolist (tone '(nil t))
      (dolist (earcon '(nil t))
        (emacsvox-test--with-transport-scheme
          (let* ((emacsvox-flyspell-use-voice voice)
                 (emacsvox-flyspell-use-tone tone)
                 (emacsvox-flyspell-use-earcon earcon)
                 (emacsvox-flyspell-tone-pitch 725)
                 (emacsvox-flyspell-tone-duration 65)
                 (emacsvox-flyspell-tone-volume 100)
                 (timeline (plist-get (emacsvox-test--capture-native-timeline
                                       (emacsvox-spelling--sample)) :timeline))
                 (spans (plist-get timeline :spans))
                 (actions (seq-filter (lambda (action)
                                        (member (plist-get action :type) '("tone" "audio")))
                                      (plist-get timeline :actions))))
            (should (equal (mapconcat (lambda (span) (plist-get span :text)) spans "")
                           "This mispeled word needs checking."))
            (should (= (length actions) (+ (if tone 1 0) (if earcon 1 0))))
            (should (eq (and (seq-some (lambda (span)
                                        (equal (plist-get span :logical_voice_id) "bolden")) spans) t)
                        voice))
            (dolist (action actions)
              (let* ((position (plist-get action :position))
                     (span-id (plist-get position :span_id))
                     (offset (plist-get position :utf8_offset))
                     (span (seq-find (lambda (span) (= (plist-get span :id) span-id)) spans)))
                (should (equal (plist-get position :affinity) "before"))
                (should (string-prefix-p "mispeled" (substring (plist-get span :text) offset)))
                (when (equal (plist-get action :type) "tone")
                  (should (= (plist-get action :frequency_hz) 725))
                  (should (= (plist-get action :duration_ms) 65)))))))))))

(defun emacsvox-spelling-test--word-voice (text)
  "Return the voice of the test word sent to the speech worker, or nil."
  (let* ((capture (emacsvox-test--capture-native-timeline text))
         (spans (plist-get (plist-get capture :timeline) :spans)))
    (cl-loop for span in spans
             when (string-search "mispeled" (plist-get span :text))
             return (plist-get span :logical_voice_id))))

(ert-deftest emacsvox-spelling-preview-follows-current-mapping ()
  "Use the current spelling face for both a flagged word and its preview."
  (emacsvox-test--with-transport-scheme
    (with-temp-buffer
      (insert "Some mispeled text.")
      (setq-local flyspell-mode t)
      (setq-local voice-setup-local-map (make-hash-table :test #'eq))
      (puthash 'flyspell-incorrect 'voice-smoothen voice-setup-local-map)
      (make-flyspell-overlay 6 14 'flyspell-incorrect 'highlight)
      (dolist (case '((voice-smoothen t "smoothen")
                      (voice-smoothen nil "default")
                      (voice-animate t "animate")
                      (inaudible t nil)
                      (inaudible nil nil)))
        (pcase-let ((`(,mapped ,emacsvox-flyspell-use-voice ,expected) case))
          (puthash 'flyspell-incorrect mapped voice-setup-local-map)
          (dolist (text (list (emacsvox-aural-source-substring 1 (point-max))
                              (emacsvox-spelling--sample)))
            (ert-info ((format "Mapping %s, voice %s, text %s"
                               mapped emacsvox-flyspell-use-voice
                               (substring-no-properties text)))
              (should (equal (emacsvox-spelling-test--word-voice text) expected)))))))))

(ert-deftest emacsvox-spelling-voices-follow-the-flag-and-restore-emphasis ()
  "A spelling voice applies while the flag and voice setting are both active."
  (emacsvox-test--with-transport-scheme
    (dolist (property '(face personality))
      (with-temp-buffer
        (insert "Some mispeled text.")
        (setq-local flyspell-mode t)
        (setq-local voice-setup-local-map (make-hash-table :test #'eq))
        (puthash 'bold 'voice-animate voice-setup-local-map)
        (puthash 'flyspell-incorrect 'voice-smoothen voice-setup-local-map)
        (put-text-property 6 14 property (if (eq property 'face) 'bold 'voice-animate))
        (make-flyspell-overlay 6 14 'flyspell-incorrect 'highlight)
        (dolist (emacsvox-flyspell-use-voice '(t nil t))
          (should (equal (emacsvox-spelling-test--word-voice
                          (emacsvox-aural-source-substring 1 (point-max)))
                         (if emacsvox-flyspell-use-voice "smoothen" "animate"))))
        (flyspell-unhighlight-at 8)
        (should (equal (emacsvox-spelling-test--word-voice
                        (emacsvox-aural-source-substring 1 (point-max)))
                       "animate"))))))

(ert-deftest emacsvox-spelling-highlight-keeps-source-silence ()
  "Spelling overlays must respect a muted personality or source face."
  (emacsvox-test--with-transport-scheme
    (dolist (property '(face personality spelling))
      (with-temp-buffer
        (insert "Some mispeled text.")
        (setq-local flyspell-mode t)
        (setq-local voice-setup-local-map (make-hash-table :test #'eq))
        (puthash 'bold 'inaudible voice-setup-local-map)
        (pcase property
          ('spelling (puthash 'flyspell-incorrect 'inaudible voice-setup-local-map))
          ('face (put-text-property 6 14 'face 'bold))
          ('personality (put-text-property 6 14 'personality 'inaudible)))
        (make-flyspell-overlay 6 14 'flyspell-incorrect 'highlight)
        (dolist (emacsvox-flyspell-use-voice '(t nil))
          (should-not (emacsvox-spelling-test--word-voice
                       (emacsvox-aural-source-substring 1 (point-max)))))))))

(ert-deftest emacsvox-spelling-highlight-off-keeps-independent-voices ()
  "Disabling the spelling voice reveals the source, even if both were Bolden."
  (emacsvox-test--with-transport-scheme
    (dolist (voice '(voice-animate voice-bolden))
      (with-temp-buffer
        (insert "Some " (propertize "mispeled" 'personality voice) " text.")
        (setq-local flyspell-mode t)
        (make-flyspell-overlay 6 14 'flyspell-incorrect 'highlight)
        (let ((emacsvox-flyspell-use-voice nil))
          (should
           (equal (emacsvox-spelling-test--word-voice
                   (emacsvox-aural-source-substring 1 (point-max)))
                  (if (eq voice 'voice-animate) "animate" "bolden"))))))))

(ert-deftest emacsvox-spelling-source-keeps-overlays-and-other-voices ()
  "Reading captures real Flyspell overlays without editing source or repeating cues."
  (emacsvox-test--with-transport-scheme
    (with-temp-buffer
      (insert "Parham Doustdar <parham90@gmail.com> writes:")
      (setq-local flyspell-mode t)
      (let ((first (make-flyspell-overlay 1 7 'flyspell-incorrect 'highlight))
            (second (make-flyspell-overlay 8 16 'flyspell-duplicate 'highlight))
            (emacsvox-flyspell-use-voice nil)
            (emacsvox-flyspell-use-tone t)
            (emacsvox-flyspell-use-earcon t)
            (emacsvox-use-icons t)
            icons)
        (put-text-property 36 42 'personality 'voice-animate)
        (set-buffer-modified-p nil)
        (let* ((original (buffer-substring (point-min) (point-max)))
               (text (emacsvox-aural-source-substring (point-min) (point-max)))
               (annotated (emacsvox-flyspell--annotate text)))
          (should (equal-including-properties original (buffer-substring (point-min) (point-max))))
          (should-not (buffer-modified-p))
          (should (eq (overlay-get first 'face) 'flyspell-incorrect))
          (should (eq (overlay-get second 'face) 'flyspell-duplicate))
          (should (eq (get-text-property 35 'personality annotated) 'voice-animate))
          (should-not (get-text-property 0 emacsvox-aural-source-faces-property annotated))
          (should (get-text-property 0 emacsvox-aural-positioned-facts-property annotated))
          (should (get-text-property 7 emacsvox-aural-positioned-facts-property annotated))
          (cl-letf (((symbol-function 'emacsvox-icon) (lambda (icon) (push icon icons)))
                    ((symbol-function 'emacsvox-aural-submit-actions)
                     (lambda (&rest _) (push 'tone icons))))
            (emacsvox-flyspell--incorrect 1 7 '("replacement"))
            (should-not icons)
            (emacsvox-flyspell--clear-read-errors)
            (emacsvox-flyspell--incorrect 1 7 '("replacement"))
            (should (equal icons '(tone)))))))))

(ert-deftest emacsvox-spelling-menu-preview-and-save ()
  "Preview uses current settings without saving; Save persists only owned options."
  (emacsvox-test--with-aural-menu
    (let ((transient--prefix (transient-prefix :command 'emacsvox-spelling :scope context))
          (emacsvox-flyspell-tone-pitch 880)
          (emacsvox-flyspell-tone-duration 40)
          (emacsvox-flyspell-tone-volume 100)
          (emacsvox-flyspell-tone-timing 'overlay)
          (tts-main-tone-volume 70)
          heard saved)
      (cl-letf (((symbol-function 'emacsvox-spelling--say) #'ignore)
                ((symbol-function 'tts-speak) (lambda (text) (setq heard text)))
                ((symbol-function 'customize-save-variable)
                 (lambda (symbol value &rest _) (push (cons symbol value) saved))))
        (emacsvox-spelling--pitch 1)
        (emacsvox-spelling--duration -1)
        (emacsvox-spelling--volume -1)
        (should (= emacsvox-flyspell-tone-volume 95))
        (should (= tts-main-tone-volume 70))
        (should (= emacsvox-flyspell-tone-pitch 905))
        (should (= emacsvox-flyspell-tone-duration 35))
        (let ((emacsvox-flyspell-use-tone nil)) (emacsvox-spelling--preview))
        (should (get-text-property 5 'emacsvox-flyspell-word heard))
        (should-not saved)
        (emacsvox-spelling--save)
        (should (= (cdr (assq 'emacsvox-flyspell-tone-pitch saved)) 905))
        (should (= (cdr (assq 'emacsvox-flyspell-tone-volume saved)) 95))
        (should (= (cdr (assq 'tts-main-tone-volume saved)) 70))
        (should (eq (cdr (assq 'emacsvox-flyspell-tone-timing saved)) 'overlay))
        (should (= (length saved) 9))))))

(ert-deftest emacsvox-spelling-volume-input-bounds-and-feedback ()
  (emacsvox-test--with-aural-menu
    (let ((transient--prefix (transient-prefix :command 'emacsvox-spelling :scope context))
          (emacsvox-flyspell-tone-volume 100) heard)
      (cl-letf (((symbol-function 'emacsvox-spelling--say) (lambda (text) (setq heard text))))
        (emacsvox-spelling--volume 1)
        (should (= emacsvox-flyspell-tone-volume 100))
        (let ((emacsvox-flyspell-tone-volume 0))
          (emacsvox-spelling--volume -1)
          (should (= emacsvox-flyspell-tone-volume 0)))
        (cl-letf (((symbol-function 'emacsvox-aural-menu--read-number) (lambda (&rest _) 35)))
          (emacsvox-spelling--volume)
          (should (equal heard "35 percent")))
        (dolist (bad '(-1 101 0.5 "quiet"))
          (cl-letf (((symbol-function 'emacsvox-aural-menu--read-number) (lambda (&rest _) bad)))
            (should-error (emacsvox-spelling--volume) :type 'user-error)
            (should (= emacsvox-flyspell-tone-volume 35))))))))

(ert-deftest emacsvox-spelling-old-worker-preview-explains-missing-support ()
  (emacsvox-test--with-aural-menu
    (let ((transient--prefix (transient-prefix :command 'emacsvox-spelling :scope context))
          (emacsvox-flyspell-tone-volume 35)
          (emacsvox-flyspell-use-tone t)
          (tts-speaker-process nil) sent)
      (cl-letf (((symbol-function 'tts-speak) (lambda (&rest _) (setq sent t)))
                ((symbol-function 'emacsvox-aural-submit-actions) (lambda (&rest _) (setq sent t))))
        (should-error (emacsvox-spelling--preview-tone) :type 'user-error)
        (should-error (emacsvox-spelling--preview) :type 'user-error)
        (should-not sent)
        (should (= emacsvox-flyspell-tone-volume 35))
        (let ((emacsvox-flyspell-use-tone nil))
          (emacsvox-spelling--preview)
          (should sent))))))

(ert-deftest emacsvox-spelling-tone-preview-interrupts-main-before-delivery ()
  "Preview replaces existing main speech without stopping notifications."
  (omnivox-native-runtime-test--with-speech
    (omnivox-rich-tone-test--enable speaker)
    (with-temp-buffer
      (let ((transient--prefix
             (transient-prefix :command 'emacsvox-spelling
                               :scope (emacsvox-aural-menu--capture nil)))
            (emacsvox-flyspell-tone-shape '(:waveform sine))
            (emacsvox-flyspell-tone-volume 100)
            (emacsvox-aural-submission-delivery-policy nil)
            events)
        (cl-letf (((symbol-function 'tts--interrupt-process)
                   (lambda (owner &optional notifications _preserved)
                     (push (list 'stop owner notifications) events)))
                  ((symbol-function 'process-send-string)
                   (lambda (owner text) (push (list 'write owner text) events))))
          (emacsvox-spelling--preview-tone)
          (setq events (nreverse events))
          (should (equal (car events) (list 'stop speaker nil)))
          (should (equal (seq-filter (lambda (event) (eq (car event) 'stop)) events)
                         (list (list 'stop speaker nil))))
          (should (seq-some (lambda (event)
                              (and (eq (car event) 'write)
                                   (eq (cadr event) speaker)
                                   (string-match-p "emacsvox_tone" (caddr event))))
                            (cdr events)))
          ;; Unsupported previews must fail before disturbing current speech.
          (setq events nil)
          (process-put speaker emacsvox-aural--presentation-tone-process-property 1)
          (let ((emacsvox-flyspell-tone-volume 35))
            (should-error (emacsvox-spelling--preview-tone) :type 'user-error))
          (should-not events))))))

(ert-deftest emacsvox-spelling-volume-and-timing-match-reading-editing-and-preview ()
  (omnivox-native-runtime-test--with-speech
   (omnivox-rich-tone-test--enable speaker)
   (process-put speaker omnivox--choice-registration-property nil)
   (omnivox-native-runtime-test--register)
   (dolist (emacsvox-flyspell-tone-timing '(insert overlay))
     (with-temp-buffer
       (insert "misspelt word")
       (let ((transient--prefix (transient-prefix :command 'emacsvox-spelling
                                                  :scope (emacsvox-aural-menu--capture nil)))
             (emacsvox-use-icons t)
             (emacsvox-flyspell-tone-pitch 880)
             (emacsvox-flyspell-tone-duration 40)
             (emacsvox-flyspell-tone-volume 35)
             (emacsvox-flyspell-use-tone t)
             (emacsvox-flyspell-use-earcon nil)
             (emacsvox-flyspell--read-errors nil))
         (setq writes nil)
         (emacsvox-spelling--preview)
         (let* ((document (omnivox-choice-consumer-test--timeline (car writes)))
                (tone (seq-find (lambda (action) (equal (plist-get action :type) "tone"))
                                (plist-get document :actions))))
           (should (= (plist-get document :protocol_version) 6))
           (should (= (plist-get tone :volume) 0.35))
           (should (equal (plist-get tone :mode) (symbol-name emacsvox-flyspell-tone-timing))))
         (dolist (action (list #'emacsvox-spelling--preview-tone
                               (lambda () (emacsvox-flyspell--incorrect 1 5 '("word")))))
           (setq writes nil)
           (funcall action)
           (should (seq-some (lambda (write)
                               (string-match-p
                                (format "emacsvox_tone 2 %s 880 40 0.35 sine classic"
                                        emacsvox-flyspell-tone-timing)
                                (cdr write)))
                             writes))))))))

(ert-deftest emacsvox-spelling-menu-graphical-navigation ()
  "Enter from Speech settings, adjust focused pitch, and return to its item."
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (emacsvox-test--with-aural-menu
      (switch-to-buffer source)
      (local-set-key (kbd "<f8>") #'emacsvox-aural-menu)
      (let ((transient--prefix nil) (transient-show-menu t)
            (emacsvox-flyspell-use-tone nil)
            (emacsvox-flyspell-tone-pitch 880)
            (emacsvox-flyspell-tone-timing 'insert)
            (emacsvox-flyspell-tone-volume 100))
        (unwind-protect
            (progn
              (execute-kbd-macro (kbd "<f8> s f t"))
              (should (eq (oref transient--prefix command) 'emacsvox-spelling))
              (should emacsvox-flyspell-use-tone)
              (with-selected-window transient--window
                (transient--goto-button
                 (seq-find (lambda (suffix) (eq (oref suffix command) 'emacsvox-spelling--pitch))
                           transient--suffixes)))
              (execute-kbd-macro (kbd "S-<right>"))
              (should (= emacsvox-flyspell-tone-pitch 905))
              (with-selected-window transient--window
                (transient--goto-button
                 (seq-find (lambda (suffix) (eq (oref suffix command) 'emacsvox-spelling--volume))
                           transient--suffixes)))
              (execute-kbd-macro (kbd "S-<left>"))
              (should (= emacsvox-flyspell-tone-volume 95))
              (cl-letf (((symbol-function 'emacsvox-aural-menu--read-number) (lambda (&rest _) 35)))
                (execute-kbd-macro (kbd "RET")))
              (should (= emacsvox-flyspell-tone-volume 35))
              (should (string-match-p "shared" (documentation 'emacsvox-spelling--volume)))
              (execute-kbd-macro (kbd "m <down>"))
              (should (eq (oref transient--prefix command) 'emacsvox-spelling-timing))
              (should (eq emacsvox-flyspell-tone-timing 'insert))
              (execute-kbd-macro (kbd "q"))
              (with-selected-window transient--window
                (should (eq (oref (button-get (button-at (point)) 'button-data) command)
                            'emacsvox-spelling-timing)))
              (execute-kbd-macro (kbd "m <down> RET"))
              (should (eq emacsvox-flyspell-tone-timing 'overlay))
              (should (eq (oref transient--prefix command) 'emacsvox-spelling))
              (with-selected-window transient--window
                (should (eq (oref (button-get (button-at (point)) 'button-data) command)
                            'emacsvox-spelling-timing)))
              (execute-kbd-macro (kbd "m"))
              (with-selected-window transient--window
                (should (eq (oref (button-get (button-at (point)) 'button-data) command)
                            'emacsvox-spelling--alongside)))
              (execute-kbd-macro (kbd "? a"))
              (with-current-buffer "*Help*"
                (should (string-match-p "without inserting tone pauses" (buffer-string))))
              (execute-kbd-macro (kbd "q"))
              (should (eq (oref transient--prefix command) 'emacsvox-spelling-timing))
              (execute-kbd-macro (kbd "q"))
              (execute-kbd-macro (kbd "q"))
              (should (eq (oref transient--prefix command) 'emacsvox-aural-menu-speech)))
          (when transient--prefix (execute-kbd-macro (kbd "C-q"))))))))


(defmacro emacsvox-tone-test--with-draft (&rest body)
  "Run BODY with a private spelling draft and source context."
  (declare (indent 0) (debug t))
  `(emacsvox-test--with-aural-menu
     (let* ((emacsvox-flyspell-tone-pitch 880)
            (emacsvox-flyspell-tone-duration 40)
            (emacsvox-flyspell-tone-volume 35)
            (emacsvox-flyspell-tone-timing 'overlay)
            (emacsvox-flyspell-tone-shape '(:waveform sine))
            (provider (list :label "Spelling tone (global draft)"
                            :read #'emacsvox-spelling--tone-data
                            :apply #'emacsvox-spelling--apply-tone
                            :preview #'emacsvox-spelling--preview-draft))
            (state (list :provider provider :draft (emacsvox-spelling--tone-data)))
            (transient--prefix
             (transient-prefix :command 'emacsvox-tone-editor
                               :scope (append (list :tone-editor state) context))))
       ,@body)))

(ert-deftest emacsvox-tone-editor-draft-preview-apply-and-save ()
  (emacsvox-tone-test--with-draft
    (let (sample tone heard saved)
      (cl-letf (((symbol-function 'emacsvox-tone-editor--say) (lambda (text) (push text heard)))
                ((symbol-function 'emacsvox-spelling--preview)
                 (lambda () (setq sample (list emacsvox-flyspell-tone-pitch emacsvox-flyspell-tone-shape
                                                emacsvox-flyspell-use-tone emacsvox-flyspell-tone-timing))))
                ((symbol-function 'emacsvox-spelling--preview-tone)
                 (lambda () (setq tone emacsvox-flyspell-tone-shape)))
                ((symbol-function 'customize-save-variable)
                 (lambda (symbol value &rest _) (push (cons symbol value) saved))))
        (emacsvox-tone-editor--number :pitch 1)
        (should (equal heard '("905 Hz")))
        (emacsvox-tone-editor--put :waveform 'triangle)
        (emacsvox-tone-editor--put :envelope 'adsr)
        ;; Timing can change outside this draft and must remain authoritative.
        (setq emacsvox-flyspell-tone-timing 'insert)
        (emacsvox-tone-editor--sample)
        (emacsvox-tone-editor--tone)
        (should (= (car sample) 905))
        (should (nth 2 sample))
        (should (eq (nth 3 sample) 'insert))
        (should (equal (cadr sample) tone))
        (should (= emacsvox-flyspell-tone-pitch 880))
        (should (equal emacsvox-flyspell-tone-shape '(:waveform sine)))
        (should-not saved)
        (emacsvox-tone-editor--apply)
        (should (= emacsvox-flyspell-tone-pitch 905))
        (should (equal emacsvox-flyspell-tone-shape tone))
        (emacsvox-tone-editor--save)
        (should (= (length saved) 4))
        (should-not (assq 'emacsvox-flyspell-tone-timing saved))
        (should (eq emacsvox-flyspell-tone-timing 'insert))
        (should (equal (cdr (assq 'emacsvox-flyspell-tone-shape saved)) tone))
        (should-not (assq 'tts-main-tone-volume saved))
        (emacsvox-tone-editor--reset)
        (should-not (plist-member (plist-get state :draft) :timing))
        (should (eq emacsvox-flyspell-tone-timing 'insert))
        (should (eq (emacsvox-tone-editor--get :waveform) 'sine))
        (should (equal emacsvox-flyspell-tone-shape tone))))))

(ert-deftest emacsvox-tone-editor-presets-and-comparison-stay-private ()
  (emacsvox-tone-test--with-draft
    (let ((emacsvox-tone-presets nil) heard saved)
      (cl-letf (((symbol-function 'emacsvox-tone-editor--say) #'ignore)
                ((symbol-function 'transient--stack-pop) #'ignore)
                ((symbol-function 'transient--show) #'ignore)
                ((symbol-function 'emacsvox-spelling--preview-tone)
                 (lambda () (push emacsvox-flyspell-tone-pitch heard)))
                ((symbol-function 'customize-save-variable)
                 (lambda (symbol value &rest _) (setq saved (cons symbol value)))))
        (emacsvox-tone-editor--load-preset "Rounded beep" (cddr (nth 1 emacsvox-tone-editor--presets)))
        (emacsvox-tone-editor--tone)
        (emacsvox-tone-editor--current)
        (should (equal heard '(880 660)))
        (should (= emacsvox-flyspell-tone-pitch 880))
        (emacsvox-tone-editor--number :pitch 1)
        (should (= (plist-get (cddr (nth 1 emacsvox-tone-editor--presets)) :pitch) 660))
        (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "My cue")))
          (emacsvox-tone-editor--save-preset))
        (should (eq (car saved) 'emacsvox-tone-presets))
        (should (= (plist-get (cdr (assoc "My cue" (cdr saved))) :pitch) 685))
        (should (= emacsvox-flyspell-tone-pitch 880))
        (emacsvox-tone-editor--apply)
        (emacsvox-tone-editor--current)
        (should (= (car heard) 685))
        (setq emacsvox-tone-presets (cdr saved))
        (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "my cue"))
                  ((symbol-function 'y-or-n-p) (lambda (&rest _) nil)))
          (should-error (emacsvox-tone-editor--save-preset) :type 'user-error))
        (should (= (length emacsvox-tone-presets) 1))))))

(ert-deftest emacsvox-tone-editor-invalid-input-does-not-change-draft ()
  (emacsvox-tone-test--with-draft
    (let ((original (copy-tree (plist-get state :draft))))
      (dolist (value '(nil -1 60001 1.5 0.0e+NaN))
        (cl-letf (((symbol-function 'emacsvox-aural-menu--read-number) (lambda (&rest _) value)))
          (should-error (emacsvox-tone-editor--attack))
          (should (equal (plist-get state :draft) original)))))))

(ert-deftest emacsvox-tone-editor-reading-editing-and-preview-use-shape ()
  (omnivox-native-runtime-test--with-speech
    (omnivox-rich-tone-test--enable speaker)
    (process-put speaker omnivox--choice-registration-property nil)
    (omnivox-native-runtime-test--register)
    (let ((emacsvox-flyspell-tone-shape (copy-tree omnivox-rich-tone-test--shape))
          (emacsvox-flyspell-use-tone t) (emacsvox-flyspell-use-earcon nil)
          (emacsvox-flyspell-tone-volume 100) (emacsvox-flyspell-tone-timing 'overlay))
      (with-temp-buffer
        (insert "wrong word")
        (let ((transient--prefix (transient-prefix :command 'emacsvox-spelling
                                                      :scope (emacsvox-aural-menu--capture nil)))
              (emacsvox-use-icons t))
          (setq writes nil)
          (emacsvox-spelling--preview)
          (let* ((document (omnivox-choice-consumer-test--timeline (car writes)))
                 (tone (seq-find (lambda (a) (equal (plist-get a :type) "tone")) (plist-get document :actions))))
            (should (equal (plist-get tone :shape)
                           '(:waveform "triangle" :envelope (:attack_ms 5 :decay_ms 10 :sustain_level 0.4 :release_ms 15)))))
          (dolist (command (list #'emacsvox-spelling--preview-tone
                                 (lambda () (emacsvox-flyspell--clear-read-errors)
                                   (emacsvox-flyspell--incorrect 1 2 '("replacement")))))
            (setq writes nil)
            (funcall command)
            (should (seq-some (lambda (write) (string-match-p "triangle adsr 5 10 0.4 15" (cdr write))) writes))))))))

(ert-deftest emacsvox-tone-editor-graphical-draft-and-choice-navigation ()
  (skip-unless (display-graphic-p))
  (save-window-excursion
    (emacsvox-test--with-aural-menu
      (switch-to-buffer source)
      (local-set-key (kbd "<f8>") #'emacsvox-aural-menu)
      (let ((transient--prefix nil) (transient-show-menu t)
            (emacsvox-flyspell-tone-pitch 880)
            (emacsvox-flyspell-tone-shape '(:waveform sine)))
        (unwind-protect
            (progn
              (execute-kbd-macro (kbd "<f8> s f E"))
              (should (eq (oref transient--prefix command) 'emacsvox-tone-editor))
              (execute-kbd-macro (kbd "? ?"))
              (should (derived-mode-p 'emacsvox-transient-mode))
              (should (string-match-p "plays the draft tone alone" (buffer-string)))
              (should (string-match-p "S stops, without saving" (buffer-string)))
              (should (string-match-p "C-c l: Repeat the selected item" (buffer-string)))
              (should (string-match-p "discards unapplied edits" (buffer-string)))
              (execute-kbd-macro (kbd "q"))
              (should (eq (oref transient--prefix command) 'emacsvox-tone-editor))
              (with-current-buffer transient--buffer
                (should (string-match-p "Spelling tone (global draft)" (buffer-string)))
                (should-not (string-match-p "Timing:" (buffer-string)))
                (should (= 1 (how-many "Play tone alone" (point-min) (point-max))))
                (should (string-match-p "Duration:.*Shift arrows.*5 ms" (buffer-string)))
                (dolist (label '("Waveform:" "Envelope:" "Curve:"))
                  (goto-char (point-min))
                  (search-forward label)
                  (should-not (string-match-p
                               "[Aa]rrows"
                               (buffer-substring-no-properties
                                (line-beginning-position) (line-end-position))))))
              (let (previews)
                (cl-letf (((symbol-function 'emacsvox-spelling--preview-draft)
                           (lambda (_data sample) (push (if sample 'sample 'tone) previews))))
                  (execute-kbd-macro (kbd "SPC"))
                  (should (equal previews '(tone)))
                  (execute-kbd-macro (kbd "b"))
                  (should (equal previews '(tone tone)))
                  (execute-kbd-macro (kbd "P"))
                  (should (equal previews '(sample tone tone)))))
              (with-selected-window transient--window
                (transient--goto-button (transient-suffix-object 'emacsvox-tone-editor--pitch)))
              (execute-kbd-macro (kbd "S-<right>"))
              (should (= (emacsvox-tone-editor--get :pitch) 905))
              (should (= emacsvox-flyspell-tone-pitch 880))
              (cl-letf (((symbol-function 'emacsvox-aural-menu--read-number) (lambda (&rest _) 925)))
                (execute-kbd-macro (kbd "RET")))
              (should (= (emacsvox-tone-editor--get :pitch) 925))
              (execute-kbd-macro (kbd "w <down>"))
              (should (eq (emacsvox-tone-editor--get :waveform) 'sine))
              (execute-kbd-macro (kbd "? ?"))
              (should (string-match-p "browse without changing the draft" (buffer-string)))
              (should (string-match-p "Preview with Space after returning" (buffer-string)))
              (should-not (string-match-p "Shift.*adjust" (buffer-string)))
              (execute-kbd-macro (kbd "q"))
              (should (eq (emacsvox-tone-editor--get :waveform) 'sine))
              (execute-kbd-macro (kbd "q"))
              (with-selected-window transient--window
                (should (eq (oref (button-get (button-at (point)) 'button-data) command)
                            'emacsvox-tone-editor-waveform)))
              (execute-kbd-macro (kbd "w <down> RET"))
              (should (eq (emacsvox-tone-editor--get :waveform) 'triangle))
              (should (equal emacsvox-flyspell-tone-shape '(:waveform sine)))
              (execute-kbd-macro (kbd "e a"))
              (should (eq (emacsvox-tone-editor--get :envelope) 'adsr))
              (execute-kbd-macro (kbd "? a"))
              (with-current-buffer "*Help*"
                (should (string-match-p "silence to peak level" (buffer-string))))
              (execute-kbd-macro (kbd "q"))
              (should (eq (oref transient--prefix command) 'emacsvox-tone-editor))
              (execute-kbd-macro (kbd "q"))
              (should (eq (oref transient--prefix command) 'emacsvox-spelling))
              (with-selected-window transient--window
                (should (eq (oref (button-get (button-at (point)) 'button-data) command)
                            'emacsvox-spelling--edit-tone)))
              (execute-kbd-macro (kbd "E"))
              (should (= (emacsvox-tone-editor--get :pitch) 880))
              (should (eq (emacsvox-tone-editor--get :waveform) 'sine))
              (execute-kbd-macro (kbd "w p"))
              (with-selected-window transient--window
                (transient--goto-button (transient-suffix-object 'emacsvox-tone-editor--width)))
              (execute-kbd-macro (kbd "S-<right>"))
              (should (= (emacsvox-tone-editor--get :width) 55))
              (cl-letf (((symbol-function 'emacsvox-aural-menu--read-number) (lambda (&rest _) 25)))
                (execute-kbd-macro (kbd "RET")))
              (execute-kbd-macro (kbd "w s w p"))
              (should (= (emacsvox-tone-editor--get :width) 25))
              (execute-kbd-macro (kbd "t e a k e"))
              (execute-kbd-macro (kbd "<left> <down>"))
              (execute-kbd-macro (kbd "S-<right>"))
              (should (= (emacsvox-tone-editor--get :end-pitch) 905))
              (should (eq (emacsvox-tone-editor--get :curve) 'exponential))
              (should (equal emacsvox-flyspell-tone-shape '(:waveform sine)))
              (execute-kbd-macro (kbd "? u"))
              (with-current-buffer "*Help*"
                (should (string-match-p "Only Pulse uses this value" (buffer-string))))
              (execute-kbd-macro (kbd "q q E"))
              (execute-kbd-macro (kbd "L <down>"))
              (should (= (emacsvox-tone-editor--get :pitch) 880))
              (execute-kbd-macro (kbd "? 2"))
              (with-current-buffer "*Help*"
                (should (string-match-p "gradual onset" (buffer-string))))
              (execute-kbd-macro (kbd "q q"))
              (should (eq (oref transient--prefix command) 'emacsvox-tone-editor))
              (should (= (emacsvox-tone-editor--get :pitch) 880))
              (execute-kbd-macro (kbd "L <down> RET"))
              (should (= (emacsvox-tone-editor--get :pitch) 660))
              (should (= emacsvox-flyspell-tone-pitch 880))
              (execute-kbd-macro (kbd "w r e c A q E"))
              (should (eq (emacsvox-tone-editor--get :waveform) 'square))
              (execute-kbd-macro (kbd "R q"))
              (should (equal emacsvox-flyspell-tone-shape '(:waveform square))))
          (when transient--prefix (execute-kbd-macro (kbd "C-q"))))))))

(ert-deftest emacsvox-spelling-switches-graphical-save-survives-restart ()
  "Save switches with S after tone editing and restore them in a fresh Emacs."
  (skip-unless (display-graphic-p))
  (require 'emacsvox-advice)
  (let* ((custom-file (make-temp-file "emacsvox-spelling-switches-" nil ".el"))
         (user-init-file nil)
         (symbols (append emacsvox-spelling--options '(tts-main-tone-volume)))
         (defaults (mapcar (lambda (symbol) (cons symbol (default-value symbol))) symbols))
         (properties (mapcar (lambda (symbol) (cons symbol (copy-tree (symbol-plist symbol)))) symbols))
         (switches '(emacsvox-flyspell-use-voice emacsvox-flyspell-use-tone
                     emacsvox-flyspell-use-earcon)))
    (unwind-protect
        (save-window-excursion
          (emacsvox-test--with-aural-menu
            ;; A manually loaded -q profile has no init identity until setup
            ;; completes.  Save must fail without announcing success.
            (let (spoken)
              (cl-letf (((symbol-function 'emacsvox-spelling--say)
                         (lambda (text) (push text spoken))))
                (should-error (emacsvox-spelling--save) :type 'user-error))
              (should-not spoken))
            (should (zerop (file-attribute-size (file-attributes custom-file))))
            (setq user-init-file custom-file)
            (switch-to-buffer source)
            (local-set-key (kbd "<f8>") #'emacsvox-aural-menu)
            (cl-mapc #'set-default switches '(t nil t))
            (let ((transient--prefix nil) (transient-show-menu t))
              (unwind-protect
                  (progn
                    (execute-kbd-macro (kbd "<f8> s f"))
                    (dolist (expected '((nil t nil) (t nil t)))
                      (execute-kbd-macro (kbd "v t e E q S"))
                      (should (eq (oref transient--prefix command) 'emacsvox-spelling))
                      (should (equal (mapcar #'default-value switches) expected))
                      (should (> (file-attribute-size (file-attributes custom-file)) 0))
                      ;; Support Customize loaded before or after the menu.
                      (dolist (custom-first '(t nil))
                        (with-temp-buffer
                          (let* ((load-custom `(load ,custom-file nil t))
                                 (load-menu '(require 'emacsvox-spelling))
                                 (check
                                  `(progn
                                     ,(if custom-first load-custom load-menu)
                                     ,(if custom-first load-menu load-custom)
                                     (unless (equal (mapcar #'default-value ',switches) ',expected)
                                       (error "Spelling switches reverted after restart"))
                                     (cl-mapc
                                      (lambda (symbol value label)
                                        (unless (equal (emacsvox-spelling--label symbol label)
                                                       (concat label (if value ": on" ": off")))
                                          (error "Spelling menu displays stale switch state")))
                                      ',switches ',expected '("Voice" "Tone" "Earcon"))))
                                 (status
                                  (call-process
                                   (expand-file-name invocation-name invocation-directory)
                                   nil (current-buffer) nil "-Q" "--batch"
                                   "-L" emacsvox-lisp-directory "-l" "emacsvox-preamble.el"
                                   "--eval" (prin1-to-string check))))
                            (ert-info ((buffer-string)) (should (equal status 0))))))))
                (when transient--prefix (execute-kbd-macro (kbd "C-q")))))))
      (dolist (entry defaults) (set-default (car entry) (cdr entry)))
      (dolist (entry properties) (setplist (car entry) (cdr entry)))
      (when (get-file-buffer custom-file) (kill-buffer (get-file-buffer custom-file)))
      (delete-file custom-file))))

(defun emacsvox-test--capture-menu-preview (command)
  "Call COMMAND through real speech preparation and capture its wire output."
  (let* ((process (make-pipe-process :name "menu-preview-test" :noquery t))
         (tts-speaker-process process) (tts-notify-process nil)
         (tts-program "omnivox") (tts-quiet nil) (tts-stop-immediately nil)
         (tts-handle-unicode nil) (voice-lock-mode t)
         (tts-punctuation-mode 'none) (emacsvox-pronounce-table nil)
         (tts-get-voice-command (lambda (_voice) ""))
         writes)
    (unwind-protect
        (progn
          (process-put process emacsvox-aural--structured-timeline-process-property 3)
          (process-put process tts--tracked-playback-completion-property t)
          (process-put process emacsvox-aural--presentation-tone-process-property 1)
          (process-put process tts--capitalization-presentation-property t)
          (cl-letf (((symbol-function 'process-send-string)
                     (lambda (_process text) (push text writes)))
                    ((symbol-function 'tts-voice-reset-code) (lambda () "")))
            (funcall command)
            (emacsvox-aural-flush-pending-deliveries process))
          (let ((wire (apply #'concat (nreverse writes))))
            (should (string-match "emacsvox_timeline {\\([^}]+\\)}" wire))
            (list :wire wire :timeline
                  (json-parse-string
                   (decode-coding-string (base64-decode-string (match-string 1 wire)) 'utf-8)
                   :object-type 'plist :array-type 'list))))
      (tts--cancel-process-tracked-dispatches process 'cancelled)
      (delete-process process))))

(ert-deftest emacsvox-capitalization-preview-transmits-camel-case-choice ()
  "The displayed camel-case choice reaches the speech worker for every preview."
  (require 'emacsvox-capitalization)
  (emacsvox-test--with-transport-scheme
    (with-temp-buffer
      (setq-local tts-caps t emacsvox-capitalization-presentation 'tone)
      (let* ((context (emacsvox-aural-menu--capture nil))
             (transient--prefix (transient-prefix :command 'emacsvox-capitalization :scope context)))
        (dolist (split '(nil t))
          (setq-local tts-split-caps split)
          (let* ((result (emacsvox-test--capture-menu-preview #'emacsvox-capitalization--preview))
                 (wire (plist-get result :wire))
                 (text (mapconcat (lambda (span) (plist-get span :text))
                                  (plist-get (plist-get result :timeline) :spans) "")))
            (should (string-match-p (format "tts_sync_state none %d 0 " (if split 1 0)) wire))
            (should (string-match-p "readWriteBuffer" text))
            (should (string-match-p "saveCurrentFile" text))))))))

(ert-deftest emacsvox-spelling-preview-keeps-active-capitalization ()
  "Spelling samples obey the source's capitalization indication and presentation."
  (emacsvox-test--with-transport-scheme
    (with-temp-buffer
      (setq-local tts-caps t tts-split-caps nil)
      (let* ((context (emacsvox-aural-menu--capture nil))
             (transient--prefix (transient-prefix :command 'emacsvox-spelling :scope context))
             (emacsvox-flyspell-use-tone nil) (emacsvox-flyspell-use-earcon nil))
        (dolist (presentation '(tone spoken none))
          (setq-local emacsvox-capitalization-presentation presentation)
          (let* ((result (emacsvox-test--capture-menu-preview #'emacsvox-spelling--preview))
                 (timeline (plist-get result :timeline))
                 (text (mapconcat (lambda (span) (plist-get span :text)) (plist-get timeline :spans) ""))
                 (tones (seq-filter (lambda (a) (equal (plist-get a :type) "tone"))
                                    (plist-get timeline :actions))))
            (should (= (length tones) (if (eq presentation 'tone) 1 0)))
            (should (eq (and (string-match-p "cap" (downcase text)) t)
                        (eq presentation 'spoken)))))))))

(ert-deftest emacsvox-capitalization-samples-contain-several-owned-beeps ()
  "Both samples produce several beeps of the edited kind without applying it."
  (require 'emacsvox-capitalization)
  (emacsvox-test--with-transport-scheme
    (with-temp-buffer
      (let ((emacsvox-capitalization--drafts (make-hash-table :test #'eq)))
        (dolist (kind '(capital all-caps))
          (let* ((context (plist-put (emacsvox-aural-menu--capture nil) :cue-draft
                                     (emacsvox-capitalization--draft kind)))
                 (transient--prefix (transient-prefix :command 'emacsvox-capitalization-cue :scope context))
                 (before (copy-tree (default-value (emacsvox-capitalization--option kind))))
                 (result (emacsvox-test--capture-menu-preview
                          (lambda () (emacsvox-capitalization--preview-tone
                                      (emacsvox-tone-editor--data 875 30 100 '(:waveform sine)) t))))
                 (tones (seq-filter (lambda (a) (equal (plist-get a :type) "tone"))
                                    (plist-get (plist-get result :timeline) :actions))))
            (should (>= (length tones) 5))
            (dolist (tone tones) (should (= (plist-get tone :frequency_hz) 875)))
            (should (equal before (default-value (emacsvox-capitalization--option kind))))))))))

(provide 'emacsvox-spelling-tests)
;;; emacsvox-spelling-tests.el ends here

;;; emacsvox-aural-resources-tests.el --- Aural resource tests -*- lexical-binding: t; -*-

;;; Commentary:

;; Test cue intent, requirement profiles, sound-pack inheritance and fallback,
;; scheme-derived requirements, and existing ACSS voice-palette exposure.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'emacsvox-aural-resources)

(defvar emacsvox-test--sound-pack-read-evaluated nil)

(defconst emacsvox-test--sounds-directory
  (expand-file-name
   "../sounds"
   (file-name-directory (or load-file-name buffer-file-name)))
  "Bundled sounds directory used by resource-provider tests.")

(defun emacsvox-test--resource-file (directory name)
  "Create empty Ogg NAME in DIRECTORY and return its path."
  (let ((file (expand-file-name (concat name ".ogg") directory)))
    (write-region "" nil file nil 'silent)
    file))

(defun emacsvox-test--sound-pack-manifest (directory data)
  "Write sound-pack manifest DATA in DIRECTORY and return its path."
  (let ((file
         (expand-file-name
          emacsvox-aural-resource-pack-manifest directory)))
    (write-region data nil file nil 'silent)
    file))

(defmacro emacsvox-test--with-resource-directory (&rest body)
  "Run BODY with temporary parent and child resource directories."
  (declare (indent 0) (debug t))
  `(let* ((root (make-temp-file "emacsvox-resources-" t))
          (parent-directory (expand-file-name "parent" root))
          (child-directory (expand-file-name "child" root)))
     (make-directory parent-directory)
     (make-directory child-directory)
     (unwind-protect
         (progn ,@body)
       (delete-directory root t))))

(defmacro emacsvox-test--with-empty-resource-packs (&rest body)
  "Run BODY with an isolated resource-pack registry."
  (declare (indent 0) (debug t))
  `(let ((emacsvox-aural-resource-pack-registry
          (make-hash-table :test #'eq))
         (emacsvox-aural-resource-overlay-registry
          (make-hash-table :test #'eq))
         (emacsvox-aural-personal-sound-packs-directory nil)
         (emacsvox-aural-disabled-resource-overlays nil)
         (emacsvox-aural-resource-packs-changed-hook nil)
         (emacsvox-aural-resource-overlays-changed-hook nil)
         (emacsvox-aural-resource-generation 0)
         (emacsvox-aural--effective-assets-cache
          (make-hash-table :test #'equal))
         (emacsvox-aural--resource-spatialization-cache
          (make-hash-table :test #'equal)))
     ,@body))

(ert-deftest emacsvox-aural-resources-cache-effective-assets-by-generation ()
  "Cue resolution reuses cached assets without exposing the cached table."
  (emacsvox-test--with-resource-directory
    (emacsvox-test--with-empty-resource-packs
      (emacsvox-test--resource-file parent-directory "button")
      (emacsvox-aural-register-resource-pack
       'test
       :summary "Test"
       :directory parent-directory)
      (let ((builds 0)
            (original
             (symbol-function
              'emacsvox-aural--build-effective-assets)))
        (cl-letf
            (((symbol-function 'emacsvox-aural--build-effective-assets)
              (lambda (&rest arguments)
                (cl-incf builds)
                (apply original arguments))))
          (let ((first (emacsvox-aural-effective-assets 'test))
                (second (emacsvox-aural-effective-assets 'test)))
            (should (= builds 1))
            (should-not (eq first second))
            (puthash 'private "/tmp/private.ogg" first)
            (should-not (gethash 'private second))
            (should-not
             (gethash
              'private
              (emacsvox-aural-effective-assets 'test))))
          (emacsvox-aural-resolve-cue 'button 'test)
          (should (= builds 1))
          (emacsvox-test--resource-file parent-directory "item")
          (let ((generation emacsvox-aural-resource-generation))
            (emacsvox-aural-refresh-resource-pack 'test)
            (should
             (> emacsvox-aural-resource-generation generation)))
          (should
           (gethash
            'item
            (emacsvox-aural-effective-assets 'test)))
          (should (= builds 2)))))))

(ert-deftest emacsvox-aural-resources-cache-ownership-by-generation ()
  "Spatial ownership is recomputed only after a resource change."
  (emacsvox-test--with-resource-directory
    (emacsvox-test--with-empty-resource-packs
      (let ((resource
             (emacsvox-test--resource-file
              parent-directory "button")))
        (emacsvox-aural-register-resource-pack
         'test
         :summary "Test"
         :directory parent-directory
         :default-spatialization 'stereo)
        (let ((computations 0)
              (original
               (symbol-function
                'emacsvox-aural--compute-resource-spatialization)))
          (cl-letf
              (((symbol-function
                 'emacsvox-aural--compute-resource-spatialization)
                (lambda (&rest arguments)
                  (cl-incf computations)
                  (apply original arguments))))
            (should
             (eq
              (emacsvox-aural-resource-spatialization resource 'test)
              'stereo))
            (should
             (eq
              (emacsvox-aural-resource-spatialization resource 'test)
              'stereo))
            (should (= computations 1))
            (emacsvox-aural--resource-packs-changed 'test)
            (should
             (eq
              (emacsvox-aural-resource-spatialization resource 'test)
              'stereo))
            (should (= computations 2))))))))

(ert-deftest emacsvox-aural-resources-register-intent-for-every-bundled-cue ()
  "Shared and prompt assets have registered intent descriptions."
  (should (= (length emacsvox-aural-legacy-complete-cues) 55))
  (dolist
      (definition
       (append
        emacsvox-aural--legacy-cue-definitions
        emacsvox-aural--prompt-cue-definitions))
    (let ((cue (emacsvox-aural-cue (car definition))))
      (should cue)
      (should
       (equal
        (emacsvox-aural-cue-summary cue)
        (cadr definition)))))
  (should-not (memq 'shutdown emacsvox-aural-legacy-complete-cues)))

(ert-deftest emacsvox-aural-resources-register-mail-state-earcon ()
  "Mail states have module-owned defaults with generic fallbacks."
  (emacsvox-test--with-empty-resource-packs
    (emacsvox-aural-register-bundled-resources
     emacsvox-test--sounds-directory)
    (let ((overlay (emacsvox-aural-resource-overlay 'mail-earcons)))
      (should overlay)
      (should (eq (emacsvox-aural-resource-overlay-owner overlay) 'mail))
      (dolist
          (definition
           '((mail-forwarded right "mail-forwarded.ogg")
             (mail-has-attachment doc "mail-has-attachment.ogg")
             (mail-replied left "mail-replied.ogg")
             (mail-unread new-mail "mail-unread.ogg")))
        (let ((cue (emacsvox-aural-cue (nth 0 definition))))
          (should cue)
          (should (eq (emacsvox-aural-cue-owner cue) 'mail))
          (should
           (eq
            (emacsvox-aural-cue-fallback cue)
            (nth 1 definition)))
          (should
           (equal
            (emacsvox-aural-resolve-cue
             (nth 0 definition) 'chimes)
            (expand-file-name
             (concat "modules/mail/" (nth 2 definition))
             emacsvox-test--sounds-directory))))))))

(ert-deftest emacsvox-aural-resources-agent-input-bundles-pop-and-collapse ()
  "Input cues use the selected recordings across packs, with generic fallbacks."
  (emacsvox-test--with-empty-resource-packs
    (emacsvox-aural-register-bundled-resources
     emacsvox-test--sounds-directory)
    (emacsvox-test--with-resource-directory
      (emacsvox-aural-register-resource-pack
       'personal-agent-test :summary "Personal Agent Shell test pack"
       :kind 'sound :directory parent-directory :parent 'accent)
      (dolist
          (entry
           '((agent-input-on open-object
              "20a3344e3b5c54c466ea1217da22431ed8b2f21b81f3c793a2acbfc09e28f0c0")
             (agent-input-off close-object
              "4f86a155fa8fe6687111fad6608b163ea3b1177dd01d05fdacb812ada8e4f6a9")))
        (let* ((id (car entry))
               (cue (emacsvox-aural-cue id))
               (file (expand-file-name
                      (format "modules/agent-shell/%s.ogg" id)
                      emacsvox-test--sounds-directory)))
          (should (eq (emacsvox-aural-cue-owner cue) 'agent-shell))
          (should (eq (emacsvox-aural-cue-fallback cue) (nth 1 entry)))
          (with-temp-buffer
            (set-buffer-multibyte nil)
            (insert-file-contents-literally file)
            (should (equal (secure-hash 'sha256 (current-buffer)) (nth 2 entry))))
          (dolist (pack '(chimes 3d accent personal-agent-test))
            (should (equal (emacsvox-aural-resolve-cue id pack) file))
            (should (eq (emacsvox-aural-resource-spatialization file pack)
                        'neutral))
            (let ((emacsvox-aural-disabled-resource-overlays '(agent-shell-earcons)))
              (should (equal (emacsvox-aural-resolve-cue id pack)
                             (emacsvox-aural-resolve-cue (nth 1 entry) pack))))))))))

(ert-deftest emacsvox-aural-resources-portable-feedback ()
  "Resolve the recorded cues across packs and preserve their stereo placement."
  (emacsvox-test--with-empty-resource-packs
    (emacsvox-aural-register-bundled-resources emacsvox-test--sounds-directory)
    (pcase-dolist
        (`(,module ,spatial . ,ids)
         '((windows pre-spatialized
            window-left window-right window-left-half window-right-half
            window-top window-bottom window-top-left window-top-right
            window-bottom-left window-bottom-right)
           (core neutral visual-line-local reminder-chime table-blank)
           (eww neutral eww-page)))
      (dolist (id ids)
        (let ((file (expand-file-name (format "modules/%s/%s.ogg" module id)
                                      emacsvox-test--sounds-directory)))
          (with-temp-buffer
            (set-buffer-multibyte nil)
            (insert-file-contents-literally file nil 0 64)
            (should (looking-at "OggS"))
            ;; The channel count follows the four-byte Vorbis version.
            (should (search-forward "\001vorbis\0\0\0\0" nil t))
            (when (eq module 'windows) (should (= 2 (char-after)))))
          (dolist (pack '(chimes 3d accent))
            (should (equal file (emacsvox-aural-resolve-cue id pack)))
            (should (eq spatial (emacsvox-aural-resource-spatialization file pack)))))))
    (let ((emacsvox-aural-disabled-resource-overlays '(window-earcons)))
      (should (equal (emacsvox-aural-resolve-cue 'window-right-half 'chimes)
                     (emacsvox-aural-resolve-cue 'right 'chimes))))))

(ert-deftest emacsvox-aural-resources-html-table-shares-quiet-default ()
  "HTML tables use the same quiet asset across bundled and personal packs."
  (emacsvox-test--with-empty-resource-packs
    (emacsvox-aural-register-bundled-resources
     emacsvox-test--sounds-directory)
    (emacsvox-test--with-resource-directory
      (emacsvox-test--resource-file parent-directory "item")
      (emacsvox-aural-register-resource-pack
       'personal-html-test :summary "Personal HTML test pack"
       :kind 'sound :directory parent-directory)
      (dolist (pack '(chimes 3d personal-html-test))
        (should
         (equal
          (emacsvox-aural-resolve-cue 'html-table pack)
          (expand-file-name "modules/html/html-table.ogg"
                            emacsvox-test--sounds-directory)))))))

(ert-deftest emacsvox-aural-resources-register-default-tones ()
  "Built-in tones retain the existing pitches and durations by name."
  (should
   (equal
    (emacsvox-aural-tone-candidates)
    '("buffer-modified" "buffer-read-only" "capital-all-caps-tone"
      "capital-letter-tone" "completion-separator"
      "edit-deletion" "edit-line-created" "edit-lowercase" "edit-uppercase"
      "field-empty" "line-decoration" "line-empty" "line-separator"
      "line-unspeakable" "line-whitespace" "notebook-cell-code"
      "notebook-cell-markdown" "notebook-cell-raw" "point-marker-tone"
      "solitaire-hole" "solitaire-stone")))
  (dolist
      (expected
       '((buffer-modified 700 100 nil)
         (buffer-read-only 250 100 nil)
         (capital-all-caps-tone 1300 20 nil)
         (capital-letter-tone 440 20 nil)
         (completion-separator 500 50 nil)
         (edit-deletion 500 75 t)
         (edit-line-created 225 75 t)
         (edit-lowercase 600 100 t)
         (edit-uppercase 800 100 t)
         (field-empty 261.6 150 t)
         (line-empty 130.8 150 t)
         (line-whitespace 261.6 150 t)
         (line-separator 523.3 150 t)
         (line-decoration 1047 150 t)
         (line-unspeakable 2093 150 t)
         (notebook-cell-code 440 150 nil)
         (notebook-cell-markdown 659.3 150 nil)
         (notebook-cell-raw 220 150 nil)
         (point-marker-tone 1200 30 nil)
         (solitaire-hole 800 100 nil)
         (solitaire-stone 400 150 nil)))
    (let ((tone (emacsvox-aural-tone (car expected))))
      (should tone)
      (should (= (emacsvox-aural-tone-pitch tone) (nth 1 expected)))
      (should (= (emacsvox-aural-tone-duration tone) (nth 2 expected)))
      (should (eq (emacsvox-aural-tone-force tone) (nth 3 expected)))))
  (dolist (id '(notebook-cell-code notebook-cell-markdown notebook-cell-raw))
    (should (eq (emacsvox-aural-tone-owner (emacsvox-aural-tone id)) 'ein))))

(ert-deftest emacsvox-aural-resources-reject-invalid-tone-definitions ()
  "The tone registry accepts only safe, complete concrete definitions."
  (let ((emacsvox-aural-tone-registry (make-hash-table :test #'eq)))
    (emacsvox-aural-register-tone
     'valid :summary "Valid" :pitch 440 :duration 100 :force nil)
    (should-error
     (emacsvox-aural-register-tone
      'valid :summary "Duplicate" :pitch 220 :duration 50)
     :type 'emacsvox-aural-resource-error)
    (dolist
        (definition
         '((bad-pitch :summary "Bad" :pitch 0 :duration 50)
           (bad-duration :summary "Bad" :pitch 220 :duration -1)
           (bad-force :summary "Bad" :pitch 220 :duration 50 :force force)))
      (should-error
       (apply #'emacsvox-aural-register-tone definition)
       :type 'emacsvox-aural-resource-error))))

(ert-deftest emacsvox-aural-resources-bundled-packs-satisfy-profile ()
  "Every bundled sound pack satisfies the legacy-complete requirements."
  (emacsvox-test--with-empty-resource-packs
    (emacsvox-aural-register-bundled-resources
     emacsvox-test--sounds-directory)
    (should (emacsvox-aural-validate-resource-registry))
    (dolist (id '(chimes 3d accent))
      (let ((report (emacsvox-aural-validate-resource-pack id)))
        (should (emacsvox-aural-resource-report-valid report))
        (should-not
         (emacsvox-aural-resource-report-missing-required report))
        (should-not
         (emacsvox-aural-resource-report-unknown-assets report))))
    (should
     (eq
      (emacsvox-aural-resource-pack-default-spatialization
       (emacsvox-aural-resource-pack '3d))
      'pre-spatialized))
    (should
      (eq
       (emacsvox-aural-resource-pack-default-spatialization
        (emacsvox-aural-resource-pack 'chimes))
       'neutral))))

(ert-deftest emacsvox-aural-resources-accent-inherits-spatial-cues ()
  "Accent supplies replacements and retains 3d recordings and their metadata."
  (emacsvox-test--with-empty-resource-packs
    (emacsvox-aural-register-bundled-resources emacsvox-test--sounds-directory)
    (should (member "accent" (emacsvox-aural-resource-pack-candidates 'sound)))
    (dolist (entry '((button "accent" neutral)
                     (section "accent" neutral)
                     (repeat-start "accent" neutral)
                     (select-object "3d" pre-spatialized)
                     (shutdown "3d" pre-spatialized)))
      (let ((resource (emacsvox-aural-resolve-cue (car entry) 'accent)))
        (should (file-readable-p resource))
        (should (string-match-p (concat "/packs/" (nth 1 entry) "/") resource))
        (should (eq (emacsvox-aural-resource-spatialization resource 'accent)
                    (nth 2 entry)))))))

(ert-deftest emacsvox-aural-resources-personal-pack-inherits-bundled-accent ()
  "A personal pack can inherit Accent during initial resource discovery."
  (emacsvox-test--with-resource-directory
    (emacsvox-test--with-empty-resource-packs
      (let* ((personal (expand-file-name "bart" root))
             (emacsvox-aural-personal-sound-packs-directory root)
             (emacsvox-aural-resource-pack-discovery-roots nil)
             (emacsvox-aural--resource-pack-discovery-registry
              emacsvox-aural-resource-pack-registry))
        (make-directory personal)
        (with-temp-file (expand-file-name "emacsvox-sound-pack.el" personal)
          (insert "(:schema-version 1 :parent accent :profiles (legacy-complete))"))
        (emacsvox-aural-register-bundled-resources emacsvox-test--sounds-directory)
        (emacsvox-aural-refresh-discovered-resource-packs)
        (dolist (cue '(button repeat-start shutdown))
          (should (equal (emacsvox-aural-resolve-cue cue 'bart)
                         (emacsvox-aural-resolve-cue cue 'accent))))))))

(ert-deftest emacsvox-aural-resources-personal-accent-overrides-bundled-copy ()
  "A personal Accent pack wins; removing it restores the bundled pack."
  (emacsvox-test--with-resource-directory
    (emacsvox-test--with-empty-resource-packs
      (let* ((personal (expand-file-name "accent" root))
             (emacsvox-aural-personal-sound-packs-directory root)
             (emacsvox-aural-resource-pack-discovery-roots nil)
             (emacsvox-aural--resource-pack-discovery-registry
              emacsvox-aural-resource-pack-registry))
        (make-directory personal)
        (let ((button (emacsvox-test--resource-file personal "button")))
          (emacsvox-aural-register-bundled-resources emacsvox-test--sounds-directory)
          (emacsvox-aural-refresh-discovered-resource-packs)
          (should (equal (emacsvox-aural-resolve-cue 'button 'accent) button)))
        (delete-directory personal t)
        (emacsvox-aural-refresh-discovered-resource-packs)
        (should (equal (emacsvox-aural-resolve-cue 'button 'accent)
                       (expand-file-name "packs/accent/button.ogg"
                                         emacsvox-test--sounds-directory)))))))

(ert-deftest emacsvox-aural-resources-discover-and-remove-local-packs ()
  "Pack candidates dynamically track qualifying immediate directories."
  (let* ((root (make-temp-file "emacsvox-pack-discovery-" t))
         (clock (expand-file-name "clock" root))
         (bart (expand-file-name "bart" root))
         (emacsvox-aural-resource-pack-registry
          (make-hash-table :test #'eq))
         (emacsvox-aural--resource-pack-discovery-registry
          emacsvox-aural-resource-pack-registry)
         (emacsvox-aural-personal-sound-packs-directory nil)
         (emacsvox-aural-resource-pack-discovery-roots nil))
    (unwind-protect
        (progn
          (make-directory clock)
          (emacsvox-test--resource-file clock "chime-15")
          (emacsvox-aural-register-bundled-resources root)
          (should-not (emacsvox-aural-resource-pack 'clock))
          (make-directory bart)
          (dolist (cue emacsvox-aural-legacy-complete-cues)
            (emacsvox-test--resource-file bart (symbol-name cue)))
          (should
           (member
            "bart"
            (emacsvox-aural-resource-pack-candidates 'sound)))
          (let ((pack (emacsvox-aural-resource-pack 'bart)))
            (should (eq (emacsvox-aural-resource-pack-origin pack)
                        'discovered))
            (should
             (equal
              (emacsvox-aural-resource-pack-summary pack)
              "Automatically discovered Bart sound pack"))
            (should
             (equal
              (emacsvox-aural-resource-pack-profiles pack)
              '(legacy-complete))))
          (delete-directory bart t)
          (should-not
           (member
            "bart"
            (emacsvox-aural-resource-pack-candidates 'sound)))
          (should-not (emacsvox-aural-resource-pack 'bart)))
      (delete-directory root t))))

(ert-deftest emacsvox-aural-resources-notify-after-discovery-removal ()
  "A completed discovery transaction reports removal exactly once."
  (let* ((root (make-temp-file "emacsvox-pack-removal-notify-" t))
         (bart (expand-file-name "bart" root))
         (emacsvox-aural-resource-pack-registry
          (make-hash-table :test #'eq))
         (emacsvox-aural-resource-overlay-registry
          (make-hash-table :test #'eq))
         (emacsvox-aural-resource-packs-changed-hook nil)
         notifications)
    (unwind-protect
        (progn
          (make-directory bart)
          (emacsvox-test--resource-file bart "button")
          (add-hook
           'emacsvox-aural-resource-packs-changed-hook
           (lambda (id) (push id notifications)))
          (emacsvox-aural-discover-resource-packs root)
          (setq notifications nil)
          (delete-directory bart t)
          (emacsvox-aural-discover-resource-packs root)
          (should-not (emacsvox-aural-resource-pack 'bart))
          (should (equal notifications '(nil))))
      (delete-directory root t))))

(ert-deftest emacsvox-aural-resources-prefer-personal-packs-to-legacy-root ()
  "The personal pack root wins over, then falls back to, legacy `sounds/'."
  (let* ((root (make-temp-file "emacsvox-pack-roots-" t))
         (personal-root (make-temp-file "emacsvox-personal-packs-" t))
         (legacy-bart (expand-file-name "bart" root))
         (personal-bart (expand-file-name "bart" personal-root))
         (emacsvox-aural-resource-pack-registry
          (make-hash-table :test #'eq))
         (emacsvox-aural--resource-pack-discovery-registry
          emacsvox-aural-resource-pack-registry)
         (emacsvox-aural-resource-pack-discovery-roots nil)
         (emacsvox-aural-personal-sound-packs-directory personal-root))
    (unwind-protect
        (progn
          (make-directory legacy-bart)
          (emacsvox-test--resource-file legacy-bart "button")
          (emacsvox-aural-register-bundled-resources root)
          (should
           (equal
            (emacsvox-aural-resource-pack-directory
             (emacsvox-aural-resource-pack 'bart))
            legacy-bart))
          (make-directory personal-bart)
          (emacsvox-test--resource-file personal-bart "button")
          (emacsvox-aural-refresh-discovered-resource-packs)
          (should
           (equal
            (emacsvox-aural-resource-pack-directory
             (emacsvox-aural-resource-pack 'bart))
            personal-bart))
          (should
           (equal
            (car emacsvox-aural-resource-pack-discovery-roots)
            (file-name-as-directory personal-root)))
          (delete-directory personal-bart t)
          (emacsvox-aural-refresh-discovered-resource-packs)
          (should
           (equal
            (emacsvox-aural-resource-pack-directory
             (emacsvox-aural-resource-pack 'bart))
            legacy-bart)))
      (delete-directory root t)
      (delete-directory personal-root t))))

(ert-deftest emacsvox-aural-resources-discover-manifested-partial-pack ()
  "A data manifest can define inheritance and spatialization for a partial pack."
  (let* ((root (make-temp-file "emacsvox-pack-manifest-" t))
         (chimes (expand-file-name "packs/chimes" root))
         (partial (expand-file-name "personal-overlay" root))
         (emacsvox-aural-resource-pack-registry
          (make-hash-table :test #'eq))
         (emacsvox-aural-personal-sound-packs-directory nil))
    (unwind-protect
        (progn
          (make-directory chimes t)
          (make-directory partial)
          (emacsvox-test--resource-file chimes "button")
          (let ((item (emacsvox-test--resource-file partial "item")))
            (emacsvox-test--sound-pack-manifest
             partial
             (concat
              "(:schema-version 1\n"
              " :summary \"Personal overlay\"\n"
              " :parent chimes\n"
              " :profiles nil\n"
              " :default-spatialization stereo)\n"))
            (emacsvox-aural-register-bundled-resources root)
            (should
             (eq
              (emacsvox-aural-resource-pack-origin
               (emacsvox-aural-resource-pack 'chimes))
              'explicit))
            (let ((pack
                   (emacsvox-aural-resource-pack 'personal-overlay)))
              (should pack)
              (should (eq (emacsvox-aural-resource-pack-parent pack)
                          'chimes))
              (should
               (eq
                (emacsvox-aural-resource-pack-default-spatialization pack)
                'stereo))
              (should
               (equal
                (emacsvox-aural-resolve-cue
                 'button 'personal-overlay)
                (expand-file-name "button.ogg" chimes)))
              (should
               (equal
                (emacsvox-aural-resolve-cue 'item 'personal-overlay)
                item))
              (should
               (emacsvox-aural-resource-report-valid
                (emacsvox-aural-validate-resource-pack
                 'personal-overlay))))
            (emacsvox-test--sound-pack-manifest
             partial
             (concat
              "(:schema-version 1\n"
              " :summary \"Renamed overlay\"\n"
              " :parent chimes\n"
              " :profiles nil\n"
              " :default-spatialization neutral)\n"))
            (emacsvox-aural-discover-resource-packs root)
            (let ((pack
                   (emacsvox-aural-resource-pack 'personal-overlay)))
              (should
               (equal
                (emacsvox-aural-resource-pack-summary pack)
                "Renamed overlay"))
              (should
               (eq
                (emacsvox-aural-resource-pack-default-spatialization pack)
                'neutral)))
            (emacsvox-test--sound-pack-manifest
             partial
             (concat
              "(:schema-version 1\n"
              " :summary \"Invalid overlay\"\n"
              " :parent missing-pack)\n"))
            (should-error
             (emacsvox-aural-discover-resource-packs root)
             :type 'emacsvox-aural-resource-error)
            (should
             (equal
              (emacsvox-aural-resource-pack-summary
               (emacsvox-aural-resource-pack 'personal-overlay))
              "Renamed overlay"))))
      (delete-directory root t))))

(ert-deftest emacsvox-aural-resources-never-evaluate-pack-manifests ()
  "Dynamic discovery disables reader evaluation in sound-pack manifests."
  (let* ((root (make-temp-file "emacsvox-pack-safe-read-" t))
         (pack (expand-file-name "unsafe" root))
         (emacsvox-aural-resource-pack-registry
          (make-hash-table :test #'eq)))
    (unwind-protect
        (progn
          (make-directory pack)
          (emacsvox-test--sound-pack-manifest
           pack
           (concat
            "#.(progn\n"
            "    (setq emacsvox-test--sound-pack-read-evaluated t)\n"
            "    '(:schema-version 1))\n"))
          (setq emacsvox-test--sound-pack-read-evaluated nil)
          (let ((read-eval t))
            (should-error
             (emacsvox-aural-discover-resource-packs root)
             :type 'emacsvox-aural-resource-error))
          (should-not emacsvox-test--sound-pack-read-evaluated))
      (delete-directory root t))))

(ert-deftest emacsvox-aural-resources-resolve-optional-and-legacy-fallbacks ()
  "Optional shutdown and compatibility names resolve to available assets."
  (emacsvox-test--with-empty-resource-packs
    (emacsvox-aural-register-bundled-resources
     emacsvox-test--sounds-directory)
    (should
     (string-suffix-p
      "/packs/chimes/shutdown.ogg"
      (emacsvox-aural-resolve-cue 'shutdown 'chimes t)))
    (should
     (string-suffix-p
      "/packs/3d/close-object.ogg"
      (emacsvox-aural-resolve-cue 'shutdown '3d t)))
    (should
     (string-suffix-p
      "/prompts/startup.ogg"
      (emacsvox-aural-resolve-cue 'emacsvox '3d t)))
    (should
     (string-suffix-p
      "/packs/3d/repeat-end.ogg"
      (emacsvox-aural-resolve-cue 'repeat-stop '3d t)))
    (should
     (string-suffix-p
      "/packs/3d/deselect-object.ogg"
      (emacsvox-aural-resolve-cue 'unmark-object '3d t)))))

(ert-deftest emacsvox-aural-resources-point-marker-has-a-portable-fallback ()
  "The point earcon works in every bundled pack without a new sound file."
  (let ((cue (emacsvox-aural-cue 'point-marker)))
    (should cue)
    (should (eq (emacsvox-aural-cue-owner cue) 'core))
    (should (eq (emacsvox-aural-cue-fallback cue) 'button))))

(ert-deftest emacsvox-aural-resources-require-button-for-standalone-pack ()
  "A sound pack without inherited button fallback is not standalone-valid."
  (emacsvox-test--with-resource-directory
    (emacsvox-test--with-empty-resource-packs
      (emacsvox-test--resource-file parent-directory "item")
      (emacsvox-aural-register-resource-pack
       'partial
       :summary "Partial"
       :directory parent-directory)
      (let ((report (emacsvox-aural-validate-resource-pack 'partial)))
        (should-not (emacsvox-aural-resource-report-valid report))
        (should
         (equal
          (emacsvox-aural-resource-report-missing-required report)
          '(button)))))))

(ert-deftest emacsvox-aural-resources-inherit-and-overlay-assets ()
  "A child pack inherits fallback assets and overlays matching names."
  (emacsvox-test--with-resource-directory
    (emacsvox-test--with-empty-resource-packs
      (let ((button
             (emacsvox-test--resource-file parent-directory "button"))
            (parent-item
             (emacsvox-test--resource-file parent-directory "item"))
            (child-item
             (emacsvox-test--resource-file child-directory "item")))
        (emacsvox-aural-register-resource-pack
         'parent :summary "Parent" :directory parent-directory)
        (emacsvox-aural-register-resource-pack
         'child
         :summary "Child"
         :directory child-directory
         :parent 'parent)
        (should
         (equal
          (emacsvox-aural-resolve-cue 'button 'child)
          button))
        (should-not (equal parent-item child-item))
        (should
         (equal
          (emacsvox-aural-resolve-cue 'item 'child)
          child-item))
        (should
         (emacsvox-aural-resource-report-valid
         (emacsvox-aural-validate-resource-pack 'child)))))))

(ert-deftest emacsvox-aural-resources-spatialization-follows-asset-owner ()
  "An inherited asset retains its provider's spatialization metadata."
  (emacsvox-test--with-resource-directory
    (emacsvox-test--with-empty-resource-packs
      (let ((parent-item
             (emacsvox-test--resource-file parent-directory "item"))
            (child-button
             (emacsvox-test--resource-file child-directory "button")))
        (emacsvox-aural-register-resource-pack
         'parent
         :summary "Pre-spatialized parent"
         :directory parent-directory
         :default-spatialization 'pre-spatialized)
        (emacsvox-aural-register-resource-pack
         'child
         :summary "Neutral child"
         :directory child-directory
         :parent 'parent)
        (should
         (eq
          (emacsvox-aural-resource-spatialization
           (emacsvox-aural-resolve-cue 'item 'child)
           'child)
          'pre-spatialized))
        (should
         (eq
          (emacsvox-aural-resource-spatialization child-button 'child)
          'neutral))
        (should
         (equal
          (emacsvox-aural-resolve-cue 'item 'child)
          parent-item))))))

(ert-deftest emacsvox-aural-resources-compose-module-earcon-overlays ()
  "The active pack overrides a module default before its generic fallback."
  (let ((emacsvox-aural-cue-registry
         (copy-hash-table emacsvox-aural-cue-registry)))
    (emacsvox-test--with-resource-directory
      (emacsvox-test--with-empty-resource-packs
        (let* ((plain-directory (expand-file-name "plain" root))
               (notmuch-directory
                (expand-file-name "notmuch" parent-directory))
               (plain-fallback
                (progn
                  (make-directory plain-directory)
                  (emacsvox-test--resource-file
                   plain-directory "button")
                  (emacsvox-test--resource-file
                   plain-directory "item")))
               (bart-fallback
                (progn
                  (emacsvox-test--resource-file
                   parent-directory "button")
                  (emacsvox-test--resource-file
                   parent-directory "item")))
               (module-default
                (emacsvox-test--resource-file
                 child-directory "notmuch-attachment"))
               (module-override
                (progn
                  (make-directory notmuch-directory)
                  (emacsvox-test--resource-file
                   notmuch-directory "notmuch-attachment"))))
          (emacsvox-aural-register-cue
           'notmuch-attachment
           :summary "A Notmuch attachment was reached"
           :fallback 'item
           :owner 'notmuch)
          (emacsvox-aural-register-resource-pack
           'plain
           :summary "Plain sounds"
           :directory plain-directory
           :default-spatialization 'neutral)
          (emacsvox-aural-register-resource-pack
           'bart
           :summary "Bart sounds"
           :directory parent-directory
           :default-spatialization 'pre-spatialized)
          (emacsvox-aural-register-resource-overlay
           'notmuch-earcons
           :summary "Notmuch-specific earcons"
           :owner 'notmuch
           :directory child-directory
           :default-spatialization 'stereo)
          (should
           (equal
            (emacsvox-aural-resolve-cue 'notmuch-attachment 'plain)
            module-default))
          (should
           (eq
            (emacsvox-aural-resource-spatialization
             module-default 'plain)
            'stereo))
          (should
           (equal
            (emacsvox-aural-resolve-cue 'notmuch-attachment 'bart)
            module-override))
          (should
           (eq
            (emacsvox-aural-resource-spatialization
             module-override 'bart)
            'pre-spatialized))
          (let ((emacsvox-aural-disabled-resource-overlays
                 '(notmuch-earcons)))
            (should
             (equal
              (emacsvox-aural-resolve-cue 'notmuch-attachment 'plain)
              plain-fallback))
            (should
             (equal
              (emacsvox-aural-resolve-cue 'notmuch-attachment 'bart)
              bart-fallback)))
          (should
           (emacsvox-aural-resource-report-valid
            (emacsvox-aural-validate-resource-pack 'bart))))))))

(ert-deftest emacsvox-aural-resources-enforce-module-overlay-ownership ()
  "A module overlay cannot supply core or another module's cue."
  (let ((emacsvox-aural-cue-registry
         (copy-hash-table emacsvox-aural-cue-registry)))
    (emacsvox-test--with-resource-directory
      (emacsvox-test--with-empty-resource-packs
        (emacsvox-test--resource-file child-directory "button")
        (should-error
         (emacsvox-aural-register-resource-overlay
          'notmuch-earcons
          :summary "Invalid Notmuch earcons"
          :owner 'notmuch
          :directory child-directory)
         :type 'emacsvox-aural-resource-error)))))

(ert-deftest emacsvox-aural-resources-report-invalid-themed-module-assets ()
  "A pack reports foreign files found below an enabled module directory."
  (let ((emacsvox-aural-cue-registry
         (copy-hash-table emacsvox-aural-cue-registry)))
    (emacsvox-test--with-resource-directory
      (emacsvox-test--with-empty-resource-packs
        (let ((notmuch-directory
               (expand-file-name "notmuch" parent-directory)))
          (make-directory notmuch-directory)
          (emacsvox-test--resource-file parent-directory "button")
          (emacsvox-test--resource-file child-directory "notmuch-attachment")
          (emacsvox-test--resource-file notmuch-directory "foreign")
          (emacsvox-aural-register-cue
           'notmuch-attachment
           :summary "A Notmuch attachment was reached"
           :fallback 'item
           :owner 'notmuch)
          (emacsvox-aural-register-resource-pack
           'bart :summary "Bart sounds" :directory parent-directory)
          (emacsvox-aural-register-resource-overlay
           'notmuch-earcons
           :summary "Notmuch-specific earcons"
           :owner 'notmuch
           :directory child-directory)
          (let ((report (emacsvox-aural-validate-resource-pack 'bart)))
            (should-not (emacsvox-aural-resource-report-valid report))
            (should
             (equal
              (emacsvox-aural-resource-report-unknown-assets report)
              '(notmuch/foreign)))))))))

(ert-deftest emacsvox-aural-resources-report-unknown-assets ()
  "Files without registered cue intent are reported."
  (emacsvox-test--with-resource-directory
    (emacsvox-test--with-empty-resource-packs
      (emacsvox-test--resource-file parent-directory "button")
      (emacsvox-test--resource-file parent-directory "mystery")
      (emacsvox-aural-register-resource-pack
       'unknown :summary "Unknown" :directory parent-directory)
      (let ((report (emacsvox-aural-validate-resource-pack 'unknown)))
        (should-not (emacsvox-aural-resource-report-valid report))
        (should
         (equal
          (emacsvox-aural-resource-report-unknown-assets report)
          '(mystery)))))))

(ert-deftest emacsvox-aural-resources-derive-requirements-from-scheme ()
  "Scheme cue actions become resource requirements."
  (emacsvox-test--with-resource-directory
    (emacsvox-test--with-empty-resource-packs
      (emacsvox-test--resource-file parent-directory "button")
      (emacsvox-test--resource-file parent-directory "item")
      (emacsvox-aural-register-resource-pack
       'focused :summary "Focused" :directory parent-directory)
      (let* ((scheme
              (emacsvox-aural-compile-scheme
               '(:schema-version 1
                 :id cue-example
                 :summary "Cue example"
                 :rules
                 ((:id before
                   :match (:role heading)
                   :render
                   (:before
                    ((:id item :kind cue :cue item))
                    :after
                    ((:id done :kind cue :cue task-done))))))))
             (required (emacsvox-aural-scheme-required-cues scheme))
             (report
              (emacsvox-aural-validate-scheme-resources scheme 'focused)))
        (should (equal required '(item task-done)))
        (should-not (emacsvox-aural-resource-report-valid report))
        (should
         (equal
          (emacsvox-aural-resource-report-missing-required report)
          '(task-done)))))))

(ert-deftest emacsvox-aural-resources-standard-voices-use-complete-data ()
  "The standard root retains raw definitions and owns Automatic choices."
  (let* ((root (emacsvox-aural-voice-palette 'acss-default))
         (data (emacsvox-aural-voice-palette-data-form root)))
    (should (emacsvox-aural-voice-palette-built-in root))
    (should (= (plist-get data :schema-version) 3))
    (should-not (plist-get data :parent))
    (should (eq (plist-get data :routing) 'owned))
    (should (equal (assq 'bolden (plist-get data :entries))
                   '(bolden :personality voice-bolden :choices nil)))
    (should (equal (assq 'telephone (plist-get data :entries))
                   '(telephone :style (:family nil :average-pitch nil
                                        :pitch-range nil :stress nil :richness nil
                                        :low-pass 5 :high-pass 5) :choices nil)))
    (should (eq (emacsvox-aural-voice 'voice-bolden) 'voice-bolden))
    (should (eq (emacsvox-aural-voice 'bolden) 'voice-bolden))))

(ert-deftest emacsvox-aural-resources-definition-api-creates-current-child ()
  "Supported definition arguments become complete entries under the root."
  (let ((emacsvox-aural-voice-palette-registry
         (copy-hash-table emacsvox-aural-voice-palette-registry)))
    (let* ((record (emacsvox-aural-register-voice-palette
                    'personal :summary "Personal" :entries '((custom . voice-bolden))))
           (data (emacsvox-aural-voice-palette-data-form record)))
      (should (= (plist-get data :schema-version) 3))
      (should (eq (plist-get data :parent) 'acss-default))
      (should (equal (plist-get data :entries)
                     '((custom :personality voice-bolden :choices nil))))
      (should (eq (emacsvox-aural-voice 'bolden 'personal) 'voice-bolden)))
    (should-error (emacsvox-aural-register-voice-palette
                   'bad :summary "Reserved" :entries '((voice-bolden . voice-annotate)))
                  :type 'emacsvox-aural-resource-error)))

(ert-deftest emacsvox-aural-resources-late-personality-updates-root ()
  "A real declaration extends the root once, after its settings are available."
  (require 'voice-setup)
  (let ((emacsvox-aural-voice-palette-registry
         (copy-hash-table emacsvox-aural-voice-palette-registry))
        (voice-setup-defined-voices (copy-sequence voice-setup-defined-voices))
        (updates 0)
        (emacsvox-aural-configuration-changed-hook nil))
    (add-hook 'emacsvox-aural-configuration-changed-hook
              (lambda ()
                (should (boundp 'test-stable-personality-settings))
                (cl-incf updates)))
    (cl-letf (((symbol-function 'voice-setup-acss-from-style)
               (lambda (&rest _) 'test-compiled-acss)))
      (eval '(defvoice test-stable-personality '(nil 0 nil 3 nil))))
    (should (eq (emacsvox-aural-voice 'test-stable-personality)
                'test-stable-personality))
    (should-not (emacsvox-aural-voice 'test-compiled-acss))
    (should (= updates 1))
    (emacsvox-aural--register-standard-personality 'test-stable-personality)
    (should (= updates 1))))

(ert-deftest emacsvox-aural-resources-generated-namespace-is-not-editable ()
  "Palette declarations cannot collide before or after real API issuance."
  (require 'voice-setup)
  (let ((emacsvox-aural-voice-palette-registry
         (copy-hash-table emacsvox-aural-voice-palette-registry))
        (voice-setup--generated-acss-table (make-hash-table :test #'eq)))
    (cl-letf (((symbol-function 'tts-define-voice-from-acss) #'ignore))
      (dolist (issued '(nil t))
        (when issued
          (voice-from-acss (make-acss))
          (voice-from-acss (make-acss :average-pitch 0)))
        (dolist (name '(acss acss-a0 acss-not-issued))
          (should-error
           (emacsvox-aural-register-voice-palette
            'bad-generated :summary "Collision" :entries (list (cons name 'voice-bolden)))
           :type 'emacsvox-aural-resource-error)
          (should-not (emacsvox-aural-voice-palette 'bad-generated)))))
    (should (emacsvox-aural-voice-palette 'acss-default))))

(ert-deftest emacsvox-aural-resources-generated-handle-is-not-a-saved-personality ()
  "Even issued handles cannot become session-dependent saved definitions."
  (require 'voice-setup)
  (let ((voice-setup--generated-acss-table (make-hash-table :test #'eq)))
    (cl-letf (((symbol-function 'tts-define-voice-from-acss) #'ignore))
      (voice-from-acss (make-acss :average-pitch 0)))
    (dolist (name '(acss-a0 acss-not-issued))
      (should-error
       (emacsvox-aural-compile-voice-palette-data
        (list :schema-version 3 :id 'saved :summary "Saved" :parent 'acss-default
              :routing 'owned :entries (list (list 'custom :personality name :choices nil))))
       :type 'emacsvox-aural-resource-error))))

(ert-deftest emacsvox-aural-resources-detect-pack-inheritance-cycle ()
  "Resource-pack inheritance cannot recurse through a cycle."
  (emacsvox-test--with-resource-directory
    (emacsvox-test--with-empty-resource-packs
      (emacsvox-aural-register-resource-pack
       'first
       :summary "First"
       :directory parent-directory
       :parent 'second)
      (emacsvox-aural-register-resource-pack
       'second
       :summary "Second"
       :directory child-directory
       :parent 'first)
      (should-error
       (emacsvox-aural-effective-assets 'first)
       :type 'emacsvox-aural-resource-error))))

(ert-deftest emacsvox-aural-resources-validate-cue-fallback-references ()
  "Resource registry validation rejects unknown and cyclic cue fallbacks."
  (let ((emacsvox-aural-cue-registry (make-hash-table :test #'eq))
        (emacsvox-aural-requirement-profile-registry
         (make-hash-table :test #'eq))
        (emacsvox-aural-resource-pack-registry
         (make-hash-table :test #'eq))
        (emacsvox-aural-voice-palette-registry
         (make-hash-table :test #'eq)))
    (emacsvox-aural-register-cue
     'first :summary "First" :fallback 'missing)
    (should-error
     (emacsvox-aural-validate-resource-registry)
     :type 'emacsvox-aural-resource-error)
    (clrhash emacsvox-aural-cue-registry)
    (emacsvox-aural-register-cue
     'first :summary "First" :fallback 'second)
    (emacsvox-aural-register-cue
     'second :summary "Second" :fallback 'first)
    (should-error
     (emacsvox-aural-validate-resource-registry)
     :type 'emacsvox-aural-resource-error)))

(ert-deftest emacsvox-aural-resources-expose-existing-acss-palette ()
  "The default palette exposes the ACSS personalities and built-in styles."
  (let ((entries
         (emacsvox-aural-effective-voice-entries 'acss-default)))
    (should (= (length entries) 36))
    (cl-loop for level from 1 for pitch in '(3 4 5 6 6.5 7 7.5 8)
             for style = (alist-get (intern (format "heading-%d" level)) entries)
             do (should (= pitch (plist-get style :average-pitch)))
             do (should (= 0.45 (emacsvox-aural-normalize-post-synthesis-value
                                 'reverb (plist-get style :reverb)))))
    (should (equal (alist-get 'default entries)
                   '(:family nil :average-pitch nil :pitch-range nil
                     :stress nil :richness nil)))
    (should (eq (alist-get 'bolden entries) 'voice-bolden))
    (should (equal (emacsvox-aural-voice 'link)
                   '(:family nil :average-pitch 4 :pitch-range nil :stress 6 :richness nil)))
    (should (eq (emacsvox-aural-voice 'smoothen) 'voice-smoothen))
    (should
     (equal
      (emacsvox-aural-voice 'telephone)
      '(:family nil :average-pitch nil :pitch-range nil :stress nil
        :richness nil :low-pass 5 :high-pass 5)))))

(ert-deftest emacsvox-aural-resources-compile-safe-personal-voice-palette ()
  "Personal palette data supports inherited personalities and complete styles."
  (let ((emacsvox-aural-voice-palette-registry
         (copy-hash-table emacsvox-aural-voice-palette-registry))
        (style
         '(:family paul :average-pitch 6 :pitch-range 4
           :stress nil :richness 7)))
    (emacsvox-aural-register-voice-palette-data
     `(:routing owned :schema-version 3 :id personal :summary "Personal voices" :parent acss-default :entries ((strong :personality voice-bolden :choices nil) (clear :style ,style :choices nil)))
     nil
     'personal-data)
    (should (eq (emacsvox-aural-voice 'strong 'personal) 'voice-bolden))
    (should (equal (emacsvox-aural-voice 'clear 'personal) style))
    (should
     (equal
      (emacsvox-aural-voice-palette-data
       (emacsvox-aural-voice-palette 'personal))
      `(:routing owned :schema-version 3 :id personal :summary "Personal voices" :parent acss-default :entries ((strong :personality voice-bolden :choices nil) (clear :style ,style :choices nil)))))))

(ert-deftest emacsvox-aural-resources-require-complete-personal-style ()
  "A named custom preset must state all five ACSS dimensions."
  (should-error
   (emacsvox-aural-compile-voice-palette-data
    '(:routing owned :parent acss-default :schema-version 3 :id incomplete :summary "Incomplete" :entries ((partial :style (:average-pitch 5) :choices nil))))
   :type 'emacsvox-aural-resource-error))

(provide 'emacsvox-aural-resources-tests)
;;; emacsvox-aural-resources-tests.el ends here

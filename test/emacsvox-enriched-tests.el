;;; emacsvox-enriched-tests.el --- Enriched advice tests -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'enriched)
(require 'ert)
(load
 (expand-file-name "../lisp/integrations/emacsvox-enriched.el"
                   (file-name-directory (or load-file-name buffer-file-name)))
 nil nil)

(ert-deftest emacsvox-enriched-advice-is-directly-registered ()
  (dolist
      (entry
       '((enriched-decode emacsvox--advice-enriched-decode-around)
         (enriched-mode emacsvox--advice-enriched-mode-after)))
    (pcase-let ((`(,target ,function) entry))
      (should (fboundp target))
      (should (advice-member-p function target)))))

(ert-deftest emacsvox-enriched-manual-region-keeps-explicit-sounds ()
  "Do not add a cue before the selection or replace a chosen cue."
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (text-mode)
    (insert "Fruit " (propertize "Apple" 'auditory-icon 'item)
            (propertize " Pear" 'justification 'left) " Plum\n")
    (emacsvox-enriched-voiceify-faces 7 17)
    (should-not (get-text-property 1 'auditory-icon))
    (should (eq 'item (get-text-property 7 'auditory-icon)))
    (should (eq 'left (get-text-property 13 'auditory-icon)))
    (should-not (get-text-property 17 'auditory-icon))
    (goto-char 1)
    (let ((wire (car (emacsvox-test--command-output 'emacsvox-speak-line))))
      (should (string-search "/item." wire))
      (should (string-search "/left." wire)))))

(defun emacsvox-enriched-test--voice (output word)
  "Find the voice requested for WORD in line review OUTPUT."
  (cl-loop for (plan text) in (emacsvox-aural-presentation-record-runs
                                (car (read (nth 2 output))))
           when (and (stringp text) (string-search word text))
           return (emacsvox-aural-concrete-content-voice-request
                   (emacsvox-aural-concrete-plan-content plan))))

(ert-deftest emacsvox-enriched-decode-follows-current-faces ()
  "Read each word in its own voice and follow subsequent formatting."
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (text-mode)
    (setq-local voice-lock-mode t voice-setup-local-map (make-hash-table))
    (puthash 'bold 'voice-animate voice-setup-local-map)
    (puthash 'italic 'voice-bolden voice-setup-local-map)
    (puthash 'underline 'voice-lighten voice-setup-local-map)
    (insert (funcall enriched-initial-annotation)
            "<flushleft><bold>Apple</bold> <italic>Pear</italic> "
            "<underline>Plum</underline></flushleft>\n")
    (let ((enriched-verbose nil))
      (enriched-decode (point-min) (point-max)))
    (goto-char (point-min))
    (let ((out (emacsvox-test--command-output 'emacsvox-speak-line)))
      (should (string-search "Apple" (car out)))
      (should (eq 'animate (emacsvox-enriched-test--voice out "Apple")))
      (should (eq 'bolden (emacsvox-enriched-test--voice out "Pear")))
      (should (eq 'lighten (emacsvox-enriched-test--voice out "Plum"))))
    (facemenu-remove-face-props 7 11)
    (let ((out (emacsvox-test--command-output 'emacsvox-speak-line)))
      (should (eq 'default (emacsvox-enriched-test--voice out "Pear"))))))

(ert-deftest emacsvox-enriched-decode-leaves-neighbour-alone ()
  "An encoded fragment can be much longer than its decoded text."
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (text-mode)
    (setq-local voice-lock-mode t voice-setup-local-map (make-hash-table))
    (puthash 'bold 'voice-animate voice-setup-local-map)
    (insert (funcall enriched-initial-annotation) "<italic>Pear</italic>\n")
    (let ((end (point)) (enriched-verbose nil))
      (insert (propertize "Melon" 'personality 'inaudible 'face 'bold
                          'justification 'right)
              " Banana\n")
      (goto-char (enriched-decode (point-min) end)))
    (should (looking-at "Melon"))
    (let ((wire (car (emacsvox-test--command-output 'emacsvox-speak-line))))
      (should (string-search "Banana" wire))
      (should-not (string-search "Melon" wire))
      (should-not (get-text-property (point) 'auditory-icon)))))

(ert-deftest emacsvox-enriched-formatting-keeps-deliberate-speech ()
  "Neither a mode change nor a manual pass can unmute a word."
  (require 'emacsvox-test-speech)
  (with-temp-buffer
    (text-mode)
    (setq-local voice-lock-mode t voice-setup-local-map (make-hash-table)
                emacsvox-audio-indentation t)
    (puthash 'bold 'voice-animate voice-setup-local-map)
    (insert (propertize "Apple" 'personality 'inaudible 'face '(bold)) " "
            (propertize "Pear" 'personality 'voice-lighten 'face '(bold)) " Plum\n")
    (goto-char (point-min))
    (let ((enriched-rerun-flag t))
      (emacsvox-test--command-output 'enriched-mode))
    (should enriched-mode)
    (dotimes (i 2)
      (when (= 1 i)
        (emacsvox-enriched-voiceify-faces (point-min) (point-max)))
      (let ((out (emacsvox-test--command-output 'emacsvox-speak-line)))
        (should (string-search "Pear" (car out)))
        (should-not (string-search "Apple" (car out)))
        (should (eq 'lighten (emacsvox-enriched-test--voice out "Pear")))))
    (setq-local voice-lock-mode nil emacsvox-audio-indentation nil)
    (let ((out (emacsvox-test--command-output 'enriched-mode)))
      (should-not enriched-mode)
      (should-not voice-lock-mode)
      (should-not emacsvox-audio-indentation)
      (should-not (string-search "voicified faces" (car out))))))

(provide 'emacsvox-enriched-tests)

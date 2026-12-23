"""Exercise the real Debian archive, relocation, source startup and release guard."""
# Copyright (C) 2026 Emacsvox contributors
# SPDX-License-Identifier: GPL-2.0-or-later

import hashlib
import importlib.util
import json
import os
from pathlib import Path
import subprocess
import tempfile
import unittest

ROOT = Path(__file__).resolve().parent.parent
SPEC = importlib.util.spec_from_file_location("package_deb", ROOT / "utils/emacsvox-package-deb.py")
DEB = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(DEB)


class DebianPackageTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.temporary = tempfile.TemporaryDirectory(prefix="emacsvox deb test ")
        cls.addClassCleanup(cls.temporary.cleanup)
        cls.work = Path(cls.temporary.name)
        cls.emacs = os.environ.get("EMACS", "emacs")
        cls.archive = DEB.package(ROOT, cls.work / "dist", cls.emacs)
        cls.extracted = cls.work / "extracted"
        subprocess.run(["dpkg-deb", "-R", str(cls.archive), str(cls.extracted)], check=True)
        cls.runtime = cls.extracted / "usr/share/emacsvox"
        cls.environment = {**os.environ, "HOME": str(cls.work / "home"),
                           "XDG_CONFIG_HOME": str(cls.work / "home/.config"),
                           "XDG_CACHE_HOME": str(cls.work / "home/.cache"),
                           "EMACS": cls.emacs, "EMACSVOX_DIR": str(cls.runtime)}
        Path(cls.environment["HOME"]).mkdir()
        for key in ("OMNIVOX_PROGRAM", "TTS_PROGRAM", "EMACSVOX_REMOTE_TOKEN_FILE"):
            cls.environment.pop(key, None)

    def test_dependencies_and_source_payload(self):
        control = (self.extracted / "DEBIAN/control").read_text()
        self.assertIn("Architecture: all\n", control)
        self.assertIn("emacs-nox (>= 1:30.2)", control)
        self.assertIn("elpa-transient (>= 0.13.3) | emacs (>= 1:31.1)", control)
        self.assertIn("Recommends: omnivox (>= 1.18.0)\n", control)
        self.assertNotIn("omnivox", control.split("Depends: ")[1].splitlines()[0])
        self.assertTrue((self.runtime / "lisp/emacsvox-loaddefs.el").is_file())
        self.assertEqual((self.runtime / "etc/lisp-directories").read_bytes(),
                         (ROOT / "etc/lisp-directories").read_bytes())
        self.assertTrue((self.runtime / "lisp/emacsvox-paths.el").is_file())
        for library in ('emacsvox-diff-mode', 'emacsvox-rpm-spec', 'emacsvox-yaml'):
            relative = f'lisp/integrations/{library}.el'
            self.assertEqual((self.runtime / relative).read_bytes(), (ROOT / relative).read_bytes())
            self.assertFalse((self.runtime / f'lisp/{library}.el').exists())
        self.assertFalse(list(self.runtime.rglob("*.elc")))
        for name in ("local.mk", ".git", "native-install.json", "servers/omnivox-bin"):
            self.assertFalse((self.runtime / name).exists())
        for name in ("postinst", "preinst", "prerm", "postrm", "conffiles"):
            self.assertFalse((self.extracted / "DEBIAN" / name).exists())
        self.assertFalse((self.extracted / "etc").exists())
        self.assertTrue((self.runtime / "sounds/packs/chimes/open-object.ogg").is_file())
        self.assertTrue((self.runtime / "LICENSES/GPL-3.0-or-later.txt").is_file())
        self.assertIn("T. V. Raman", (self.runtime / "lisp/emacsvox.el").read_text())

    def test_remote_diagnose_needs_no_speech_engine_or_token(self):
        result = subprocess.run([str(self.runtime / "bin/emacsvox"), "--remote", "--diagnose"],
                                env=self.environment, capture_output=True, text=True, check=True)
        self.assertIn("no local server", result.stdout)
        self.assertIn(str(self.runtime), result.stdout)
        self.assertEqual([], list(Path(self.environment["HOME"]).iterdir()))

    def test_ocr_launcher_preserves_relocated_paths_arguments_and_environment(self):
        launcher = self.runtime / "bin/emacsvox-paddleocr"
        self.assertTrue(launcher.is_file())
        self.assertTrue(os.access(launcher, os.X_OK))
        python = self.work / "stub python"
        python.write_text('#!/bin/sh\nprintf "%s\\n" "$EMACSVOX_PADDLEOCR_VENV" '
                          '"$XDG_DATA_HOME" "$@"\n')
        python.chmod(0o755)
        environment = {**self.environment,
                       "EMACSVOX_PADDLEOCR_PYTHON": str(python),
                       "EMACSVOX_PADDLEOCR_VENV": str(self.work / "private venv"),
                       "XDG_DATA_HOME": str(self.work / "user data")}
        arguments = ["a page's;$name.png", "--check"]
        result = subprocess.run([str(launcher), *arguments], env=environment,
                                capture_output=True, text=True, check=True)
        self.assertEqual([environment["EMACSVOX_PADDLEOCR_VENV"],
                          environment["XDG_DATA_HOME"],
                          str(self.runtime / "etc/emacsvox-paddleocr.py"), *arguments],
                         result.stdout.splitlines())

    def test_source_startup_and_offline_resources(self):
        expression = '''(progn
          (load (expand-file-name "lisp/emacsvox-loaddefs.el" emacsvox-directory))
          (dolist (command '(emacsvox-aural-menu emacsvox-aural-menu-speech
                             emacsvox-settings-buffer emacsvox-settings-diagnostics))
            (unless (and (commandp command) (autoloadp (symbol-function command)))
              (error "Packaged menu is not an interactive autoload: %s" command)))
          (when (or (featurep 'transient) (featurep 'emacsvox-aural-menu))
            (error "Loading packaged autoloads eagerly loaded menus"))
          (dolist (feature '(emacsvox-diff-mode emacsvox-rpm-spec emacsvox-yaml))
            (require feature)
            (unless (string-match-p "/lisp/integrations/"
                                    (locate-library (symbol-name feature)))
              (error "Packaged pilot library escaped the nested source tree: %s" feature)))
          (require 'emacsvox-table-reader)
          (require 'emacsvox-org-agenda-reading)
          (dolist (name '("agent-shell" "magit" "notmuch" "org"))
            (let* ((library (concat "emacsvox-" name))
                   (feature (intern library))
                   (path (format "lisp/integrations/%s/%s.el" name library)))
              (when (featurep feature)
                (error "Packaged readers activated %s" feature))
              (require feature)
              (unless (file-equal-p (locate-library library)
                                    (expand-file-name path emacsvox-directory))
                (error "Packaged integration did not resolve to %s" path))))
          (when (or (featurep 'agent-shell) (featurep 'magit) (featurep 'notmuch))
            (error "Packaged integrations loaded optional applications"))
          (require 'emacsvox-terminal)
          (when (or (featurep 'emacsvox-eterm) (featurep 'emacsvox-eat)
                    (featurep 'emacsvox-ghostel))
            (error "Packaged terminal readers loaded an adapter"))
          (require 'emacsvox-eterm)
          (unless (and (file-equal-p (symbol-file 'emacsvox--advice-term-mode-around 'defun)
                                     (expand-file-name "lisp/terminal/adapters/eterm/emacsvox-eterm.el"
                                                       emacsvox-directory))
                       (file-equal-p (symbol-file 'emacsvox-eterm-setup-keys 'defun)
                                     (expand-file-name "lisp/terminal/adapters/eterm/emacsvox-eterm-keys.el"
                                                       emacsvox-directory))
                       (not (featurep 'emacsvox-eat)) (not (featurep 'emacsvox-ghostel)))
            (error "Packaged Term adapter failed to load independently"))
          (require 'emacsvox-eat)
          (require 'emacsvox-ghostel)
          (unless (and (string-match-p "/lisp/terminal/emacsvox-terminal.el$"
                                       (symbol-file 'emacsvox-terminal--observe-screen))
                       (string-match-p "/terminal/adapters/eat/" (locate-library "emacsvox-eat"))
                       (string-match-p "/terminal/adapters/ghostel/" (locate-library "emacsvox-ghostel"))
                       (string-match-p "/terminal/readers/editors/" (locate-library "emacsvox-terminal-vim"))
                       (not (featurep 'eat)) (not (featurep 'ghostel))
                       (not (featurep 'emacsvox-terminal-vim)))
            (error "Packaged terminal integration failed to load independently"))
          (require 'eww) (require 'emacsvox-eww)
          (require 'emacsvox-ocr)
          (unless (file-executable-p emacsvox-ocr-engine)
            (error "Packaged default OCR launcher is unavailable"))
          (unless (equal "hello world" (emacsvox-dom-inner-text
              '(p nil "hello " (script nil "hidden") (b nil "world"))))
            (error "DOM compatibility failed"))
          (unless (and (fboundp 'emacsvox) (featurep 'emacsvox-eww)
                       (file-readable-p (expand-file-name "emacsvox.info" emacsvox-info-directory))
                       (file-readable-p (expand-file-name "packs/chimes/open-object.ogg" emacsvox-sounds-dir)))
            (error "Installed runtime incomplete"))
          (princ "Package source startup passed"))'''
        result = subprocess.run([str(self.runtime / "bin/emacsvox"), "--", "--batch", "--eval", expression],
                                env={**self.environment, "TTS_PROGRAM": "/bin/cat"},
                                capture_output=True, text=True)
        self.assertEqual(0, result.returncode, result.stdout + result.stderr)
        self.assertIn("Package source startup passed", result.stdout)

    def test_reproducible_archive_and_provenance(self):
        digest = hashlib.sha256(self.archive.read_bytes()).hexdigest()
        second = DEB.package(ROOT, self.work / "second", self.emacs)
        self.assertEqual(digest, hashlib.sha256(second.read_bytes()).hexdigest())
        self.assertIn(digest, second.with_suffix(".deb.sha256").read_text())
        provenance = json.loads((self.extracted / "usr/share/doc/emacsvox/BUILD-INFO.json").read_text())
        self.assertEqual("local development build", provenance["distribution"])
        self.assertIn(provenance["source_sha256"][:12], self.archive.name)

    def test_release_rejects_tree_without_checked_artifact(self):
        # A deliberately dirty isolated Git fixture exercises the actual release
        # guard without making assumptions about the developer checkout's state.
        with tempfile.TemporaryDirectory(prefix="emacsvox-deb-release-") as temporary:
            fixture = Path(temporary)
            subprocess.run(["git", "clone", "--quiet", "--no-hardlinks", str(ROOT), str(fixture)], check=True)
            news = fixture / "etc/NEWS"
            news.write_text(news.read_text().replace(
                "Emacsvox Unreleased", "Emacsvox " + (fixture / "VERSION").read_text().strip()))
            (fixture / "uncommitted-note").write_text("release must refuse this tree\n")
            result = subprocess.run([
                "python3", str(ROOT / "utils/emacsvox-package-deb.py"), "--release",
                "--source", str(fixture), "--output-dir", str(self.work / "release-dist"),
                "--emacs", self.emacs], capture_output=True, text=True)
            self.assertNotEqual(0, result.returncode)
            self.assertIn("clean", result.stdout + result.stderr)
        self.assertFalse(list((self.work / "release-dist").glob("*.deb")))


if __name__ == "__main__":
    unittest.main()

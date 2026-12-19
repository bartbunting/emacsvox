"""Exercise the EAT updater with a private ELPA tree, a real Emacs and small patches."""

# Copyright (C) 2026 Emacsvox contributors
# SPDX-License-Identifier: GPL-2.0-or-later

import contextlib
import difflib
import importlib.util
import io
import json
import os
from pathlib import Path
import sys
import tempfile
import unittest
from unittest import mock

SPEC = importlib.util.spec_from_file_location(
    "eat_patches", Path(__file__).resolve().parents[1] / "utils/emacsvox-eat-patches.py")
TOOL = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(TOOL)


class EatPatches(unittest.TestCase):
    def setUp(self):
        tree = tempfile.TemporaryDirectory(prefix="eat test ")
        self.addCleanup(tree.cleanup)
        self.root = Path(tree.name)
        self.elpa = self.root / "packages"
        self.eat = self.package("eat", "0.9.4")
        self.compat = self.package("compat", "31.1")
        self.states = [";;; -*- lexical-binding: t; -*-\n"
                       f"(defun sample-version () {n})\n(provide 'eat)\n".encode()
                       for n in range(3)]
        self.source = self.eat / "eat.el"
        self.binary = self.eat / "eat.elc"
        self.record = self.elpa / TOOL.RECORD
        self.source.write_bytes(self.states[0])
        series = self.root / "series.json"
        steps = []
        for index in (1, 2):
            patch = self.root / f"fix{index}.patch"
            patch.write_text("".join(difflib.unified_diff(
                self.states[index-1].decode().splitlines(True),
                self.states[index].decode().splitlines(True), "a/eat.el", "b/eat.el")))
            steps.append({"file": patch.name, "result": TOOL.digest(self.states[index])})
        series.write_text(json.dumps({"package": self.eat.name, "patches": steps,
                                      "original": TOOL.digest(self.states[0])}))
        tests = self.root / "test"
        tests.mkdir()
        self.test_file = tests / "check.el"
        self.test_file.write_text("(require 'ert)\n(ert-deftest sample-test () "
                                  "(should (equal (sample-version) 2)))\n")
        for patcher in (
            mock.patch.multiple(TOOL, ROOT=self.root, PATCHES=self.root, SERIES=series,
                                TESTS=("check.el",)),
            mock.patch.dict(os.environ, {"EMACSVOX_PACKAGE_DIRECTORY": str(self.elpa),
                                         "XDG_STATE_HOME": str(self.root / "state")}),
        ):
            patcher.start()
            self.addCleanup(patcher.stop)

    def package(self, name, version):
        directory = self.elpa / f"{name}-{version}"
        directory.mkdir(parents=True)
        (directory / f"{name}-pkg.el").write_text(
            f'(define-package "{name}" "{version}" "Fixture" nil)\n')
        return directory

    def invoke(self, *args, success=True):
        stream = io.StringIO()
        with mock.patch.object(sys, "argv", ["eat-patches", *args, "--emacs", os.environ["EMACS"]]), \
                contextlib.redirect_stdout(stream), contextlib.redirect_stderr(stream):
            status = TOOL.main()
        self.assertEqual(status, 0 if success else 1, stream.getvalue())
        return stream.getvalue()

    def backup(self):
        paths = list((self.root / "state").rglob("backup.json"))
        self.assertEqual(len(paths), 1)
        return str(paths[0].parent)

    def test_stock_install_check_repeat_restore(self):
        self.assertIn("0 of 2", self.invoke("check", success=False))
        self.assertFalse(self.record.exists())
        self.invoke("apply")
        self.assertEqual(self.source.read_bytes(), self.states[-1])
        self.assertTrue(self.binary.is_file())
        self.assertTrue(self.record.is_file())
        times = [path.stat().st_mtime_ns for path in (self.source, self.binary, self.record)]
        self.invoke("check")
        self.invoke("apply")
        self.assertEqual(times, [path.stat().st_mtime_ns for path in (self.source, self.binary, self.record)])
        self.invoke("restore", "--backup", self.backup())
        self.assertEqual(self.source.read_bytes(), self.states[0])
        self.assertFalse(self.binary.exists())
        self.assertFalse(self.record.exists())

    def test_resume_without_repeating_patches(self):
        self.source.write_bytes(self.states[1])
        self.binary.write_bytes(b"old byte-code")
        self.record.write_bytes(b"old record")
        (self.root / "fix1.patch").unlink()
        before = TOOL.snapshot(self.eat)
        self.assertIn("1 of 2", self.invoke("check", success=False))
        self.invoke("apply")
        self.compat.rename(self.root / "unavailable")
        self.invoke("restore", "--backup", self.backup())
        self.assertEqual(TOOL.snapshot(self.eat), before)

    def test_new_version_is_probe_only(self):
        new = self.package("eat", "0.10.0")
        (new / "eat.el").write_bytes(self.states[-1] + b";; newer source\n")
        self.assertIn("0.10.0", self.invoke("apply", success=False))
        self.invoke("probe")
        self.assertFalse((new / "eat.elc").exists())
        self.assertEqual(self.source.read_bytes(), self.states[0])
        self.assertFalse(self.record.exists())

    def test_unrecognised_source_and_symlink(self):
        self.source.write_bytes(b"(error \"unknown file was loaded\")")
        self.assertIn("Unrecognised", self.invoke("apply", success=False))
        self.source.rename(self.root / "other.el")
        self.source.symlink_to(self.root / "other.el")
        self.assertIn("regular file", self.invoke("apply", success=False))
        self.assertFalse(self.record.exists())

    def test_bad_patch_and_failed_test_leave_package_alone(self):
        before = TOOL.snapshot(self.eat)
        patch = self.root / "fix2.patch"
        expected = patch.read_bytes()
        patch.write_bytes(expected.replace(b"() 2", b"() 3"))
        self.assertIn("Unexpected EAT source", self.invoke("apply", success=False))
        patch.write_bytes(expected)
        self.test_file.write_text("(error \"synthetic failure\")")
        self.assertIn("synthetic failure", self.invoke("apply", success=False))
        self.assertEqual(TOOL.snapshot(self.eat), before)
        self.assertFalse((self.root / "state").exists())

    def test_stale_build_and_changed_backup_are_rejected(self):
        self.invoke("apply")
        saved = self.backup()
        compiled = self.binary.read_bytes()
        self.binary.write_bytes(b"changed")
        self.assertIn("byte-code or installation record", self.invoke("check", success=False))
        self.assertIn("no longer matches", self.invoke("restore", "--backup", saved, success=False))
        self.binary.write_bytes(compiled)
        (Path(saved) / "eat.el").write_bytes(b"changed")
        self.assertIn("incomplete or has changed",
                      self.invoke("restore", "--backup", saved, success=False))
        self.invoke("check")

    def test_replacing_a_package_keeps_the_previous_receipt_until_apply(self):
        self.invoke("apply")
        self.source.write_bytes(self.states[0])
        self.binary.unlink()
        before = TOOL.snapshot(self.eat)
        self.assertIn("0 of 2", self.invoke("check", success=False))
        self.assertEqual(TOOL.snapshot(self.eat), before)
        self.invoke("apply")
        self.invoke("check")
        self.assertEqual(len(list((self.root / "state").rglob("backup.json"))), 2)

    def test_partial_installation_is_reverted(self):
        before = TOOL.snapshot(self.eat)
        after = dict(before, **{"eat.el": self.states[2], "eat.elc": b"compiled"})
        replace = TOOL.replace

        def write(path, data):
            if path == self.binary:
                raise OSError("no space")
            replace(path, data)

        with mock.patch.object(TOOL, "replace", side_effect=write):
            with self.assertRaisesRegex(OSError, "no space"):
                TOOL.install(self.eat, before, after)
        self.assertEqual(TOOL.snapshot(self.eat), before)

    def test_failed_installed_check_rolls_back(self):
        self.binary.write_bytes(b"previous")
        before = TOOL.snapshot(self.eat)
        with mock.patch.object(TOOL, "probe", side_effect=(None, None, TOOL.PatchError("last check"))):
            self.assertIn("last check", self.invoke("apply", success=False))
        self.assertEqual(TOOL.snapshot(self.eat), before)

    def test_concurrent_change_prevents_replacement(self):
        old = TOOL.snapshot(self.eat)
        self.source.write_bytes(b"another edit")
        with self.assertRaisesRegex(TOOL.PatchError, "changed during preparation"):
            TOOL.install(self.eat, old, old)
        self.assertEqual(self.source.read_bytes(), b"another edit")

    def test_stall_reports_the_case_after_the_other_results(self):
        self.test_file.write_text(
            "(require 'ert)\n"
            "(ert-deftest a-stall () :tags '(eat-may-stall) (sleep-for 15))\n"
            "(ert-deftest b-failure () (should nil))\n"
            "(ert-deftest c-success () (should t))\n")
        before = TOOL.snapshot(self.eat)
        with mock.patch.object(TOOL, "PROBE_TIMEOUT", 2):
            output = self.invoke("probe", success=False)
        self.assertIn("timed out", output)
        self.assertIn("FAILED b-failure", output)
        self.assertIn("Passed c-success", output)
        self.assertTrue(output.rstrip().endswith("Running a-stall"), output)
        self.assertEqual(TOOL.snapshot(self.eat), before)

    def test_skipped_or_missing_checks_cannot_approve_an_installation(self):
        before = TOOL.snapshot(self.eat)
        self.test_file.write_text(
            "(require 'ert)\n(ert-deftest skipped-test () (ert-skip \"unavailable\"))\n")
        self.assertIn("FAILED skipped-test", self.invoke("apply", success=False))
        self.test_file.write_text("(require 'ert)\n")
        self.assertIn("No EAT tests loaded", self.invoke("apply", success=False))
        self.assertEqual(TOOL.snapshot(self.eat), before)


if __name__ == "__main__":
    unittest.main()

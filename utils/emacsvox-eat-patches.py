#!/usr/bin/env python3
"""Check and update a local ELPA installation of EAT without fetching code."""

# Copyright (C) 2026 Emacsvox contributors
# SPDX-License-Identifier: GPL-2.0-or-later

import argparse
from datetime import datetime, timezone
import hashlib
import json
import os
from pathlib import Path
import stat
import subprocess
import sys
import tempfile

ROOT = Path(__file__).resolve().parents[1]
SERIES = ROOT / "etc/eat-patches.json"
PATCHES = ROOT / "docs/evidence"
TESTS = ("eat-display.el", "eat-scroll-region.el")
PROBE_TIMEOUT = 20
RECORD = ".emacsvox-eat.json"
FILES = ("eat.el", "eat.elc", RECORD)

# Match the WSL launcher's default ELPA root. Read descriptors only.
DISCOVER = r"""
(progn
  (require 'package)
  (unless (version<= "30.2" emacs-version)
    (error "Emacsvox requires Emacs 30.2 or newer"))
  (setq package-user-dir (expand-file-name
                          (or (getenv "EMACSVOX_PACKAGE_DIRECTORY")
                              "~/.emacs.d/elpa"))
        package-directory-list nil)
  (package-load-all-descriptors)
  (cl-flet ((directory (name)
              (when-let* ((desc (cadr (assq name package-alist))))
                (package-desc-dir desc))))
    (princ (json-serialize (vector emacs-version (or (directory 'eat) "")
                                  (or (directory 'compat) ""))))))
"""

# Keep the results of the other checks if an unpatched EAT stops responding.
# Messages go to stderr immediately, including the name of a stalled test.
PROBE = r"""
(let ((ordinary (ert-select-tests '(not (tag eat-may-stall)) t))
      (guarded (ert-select-tests '(tag eat-may-stall) t))
      failed)
  (unless (or ordinary guarded) (error "No EAT tests loaded"))
  (dolist (test (append ordinary guarded))
    (when (memq test guarded)
      (message "Running %s" (ert-test-name test)))
    (if (ert-test-passed-p (ert-run-test test))
        (message "Passed %s" (ert-test-name test))
      (message "FAILED %s" (ert-test-name test))
      (setq failed t)))
  (when failed (kill-emacs 1)))
"""


class PatchError(Exception):
    """A package, patch or verification step was unsuitable."""


def run(cmd, *, data=None, timeout=30):
    env = os.environ.copy()
    env.pop("EMACSLOADPATH", None)
    try:
        result = subprocess.run(cmd, input=data, capture_output=True, timeout=timeout, env=env)
    except subprocess.TimeoutExpired as error:
        progress = (error.stderr or b"")[-1200:].decode(errors="replace").strip()
        raise PatchError(f"{cmd[0]} timed out after {timeout} seconds\n{progress}") from error
    if result.returncode:
        output = (result.stdout + result.stderr).decode(errors="replace").strip()
        raise PatchError(f"{cmd[0]} failed\n{output[-2400:]}")
    return result.stdout


def digest(data):
    return hashlib.sha256(data).hexdigest() if data is not None else None


def hashes(files):
    return {name: digest(files[name]) for name in FILES}


def load_series():
    plan = json.loads(SERIES.read_bytes())
    steps = plan["patches"]
    states = [plan["original"]] + [step["result"] for step in steps]
    if len(set(states)) != len(states):
        raise PatchError("Duplicate EAT source in the patch series")
    return plan["package"], states, steps


def prepare(source, directory, states, steps):
    """Apply only missing patches to a private copy, checking each result."""
    target = directory / "eat.el"
    target.write_bytes(source)
    index = states.index(digest(source))
    for step in steps[index:]:
        patch = PATCHES / step["file"]
        print(f"Testing {patch.name}", flush=True)
        run(["patch", "--batch", "--forward", "--fuzz=0", str(target)],
            data=patch.read_bytes())
        if digest(target.read_bytes()) != step["result"]:
            raise PatchError(f"Unexpected EAT source after {patch.name}")
    return target


def probe(emacs, compat, library):
    """Stop even if an older EAT hangs with Emacs quitting inhibited."""
    tests = [arg for name in TESTS for arg in ("-l", str(ROOT / "test" / name))]
    print(f"Checking {library}", flush=True)
    run([emacs, "-Q", "--batch", "-L", str(compat), "-L", str(library.parent),
         "-l", str(library), *tests, "--eval", PROBE],
        timeout=PROBE_TIMEOUT)


def file_in(package, name):
    # The record must survive replacement of a versioned ELPA directory.
    return (package.parent if name == RECORD else package) / name


def read_file(path):
    if path.is_symlink() or (path.exists() and not path.is_file()):
        raise PatchError(f"Expected a regular file at {path}")
    return path.read_bytes() if path.exists() else None


def snapshot(package):
    return {name: read_file(file_in(package, name)) for name in FILES}


def receipt(version, source, compiled):
    return (json.dumps({"schema": 1, "emacs": version,
                        "source": digest(source), "compiled": digest(compiled)},
                       sort_keys=True) + "\n").encode()


def backup(package, before, after):
    state = Path(os.environ.get("XDG_STATE_HOME") or Path.home() / ".local/state")
    root = state / "emacsvox/eat"
    root.mkdir(parents=True, exist_ok=True)
    stamp = datetime.now(timezone.utc).strftime("%Y%m%dT%H%M%SZ-")
    target = Path(tempfile.mkdtemp(prefix=stamp, dir=root))
    for name, data in before.items():
        if data is not None:
            (target / name).write_bytes(data)
    manifest = {"package": str(package), "before": hashes(before), "after": hashes(after)}
    (target / "backup.json").write_text(json.dumps(manifest, indent=2) + "\n")
    if read_backup(target, package, after) != before:
        raise PatchError("Could not verify the EAT backup")
    print(f"Saved the previous installation in {target}", flush=True)


def read_backup(directory, package, current):
    manifest = json.loads((directory / "backup.json").read_bytes())
    if not isinstance(manifest, dict):
        raise PatchError("Invalid EAT backup manifest")
    if manifest["package"] != str(package) or manifest["after"] != hashes(current):
        raise PatchError("The selected installation no longer matches this backup")
    saved = {name: read_file(directory / name) for name in FILES}
    if saved["eat.el"] is None or hashes(saved) != manifest["before"]:
        raise PatchError("The EAT backup is incomplete or has changed")
    return saved


def replace(path, data):
    if data is None:
        path.unlink(missing_ok=True)
        return
    mode = stat.S_IMODE(path.stat().st_mode) if path.exists() else 0o600
    stream = tempfile.NamedTemporaryFile(dir=path.parent, delete=False)
    temp = Path(stream.name)
    try:
        with stream:
            stream.write(data)
        temp.chmod(mode)
        os.replace(temp, path)
    finally:
        temp.unlink(missing_ok=True)


def install(package, before, after, verify=None):
    if snapshot(package) != before:
        raise PatchError("EAT changed during preparation. Check it again.")
    changed = []
    try:
        for name in FILES:
            if before[name] != after[name]:
                replace(file_in(package, name), after[name])
                changed.append(name)
        if snapshot(package) != after:
            raise PatchError("The installed files differ from the prepared copy")
        if verify:
            verify()
    except BaseException:
        for name in changed:
            replace(file_in(package, name), before[name])
        raise


def maintain(args):
    emacs = args.emacs
    version, eat, compat = json.loads(run([emacs, "-Q", "--batch", "--eval", DISCOVER]))
    eat = args.eat_dir or eat
    compat = args.compat_dir or compat
    if not eat:
        raise PatchError("Install EAT or supply --eat-dir")
    package = Path(eat).expanduser().absolute()
    print(f"Emacs {version}, EAT at {package}", flush=True)
    if args.action != "restore":
        if not compat:
            raise PatchError("Install Compat or supply --compat-dir")
        compat = Path(compat).expanduser().resolve()
    if args.action == "probe":
        probe(emacs, compat, package / "eat.el")
        print("Source tests passed. No files were installed.")
        return

    name, states, steps = load_series()
    if package.is_symlink() or package.name != name:
        raise PatchError(f"Only a local {name} directory is supported. "
                         "Test a trusted version with make eat-patches-probe.")
    current = snapshot(package)
    if args.action == "restore":
        saved = read_backup(args.backup, package, current)
        install(package, current, saved)
        print("Previous EAT installation restored. Start a fresh Emacs.")
        return

    source, compiled = current["eat.el"], current["eat.elc"]
    identity = digest(source)
    if identity not in states:
        raise PatchError("Unrecognised eat.el. Test a trusted version with make eat-patches-probe.")
    ready = (identity == states[-1] and compiled is not None
             and current[RECORD] == receipt(version, source, compiled))
    if ready:
        probe(emacs, compat, package / "eat.el")
        probe(emacs, compat, package / "eat.elc")
        print("EAT fixes and byte-code verified. Nothing to change.")
        return
    if args.action == "check":
        count = states.index(identity)
        reason = f"{count} of {len(steps)} patches present."
        if count == len(steps):
            reason += " The byte-code or installation record needs updating."
        raise PatchError(f"{reason} Run make eat-patches-apply to prepare and verify EAT.")

    with tempfile.TemporaryDirectory(prefix="emacsvox-eat-") as temp:
        staged = prepare(source, Path(temp), states, steps)
        probe(emacs, compat, staged)
        run([emacs, "-Q", "--batch", "-L", str(compat), "-L", temp,
             "-f", "batch-byte-compile", str(staged)])
        binary = staged.with_suffix(".elc")
        probe(emacs, compat, binary)
        source, compiled = staged.read_bytes(), binary.read_bytes()
    updated = {"eat.el": source, "eat.elc": compiled,
               RECORD: receipt(version, source, compiled)}
    backup(package, current, updated)
    install(package, current, updated, lambda: probe(emacs, compat, package / "eat.elc"))
    print("EAT fixes installed and verified. Start a fresh Emacs.")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("action", choices=("check", "apply", "restore", "probe"),
                        help="check a managed installation, apply verified patches, "
                             "restore a backup or test a trusted source file without installing")
    parser.add_argument("--emacs", default="emacs", help="Emacs 30.2 or later")
    parser.add_argument("--eat-dir", help="directory containing eat.el")
    parser.add_argument("--compat-dir", help="directory containing compat.el")
    parser.add_argument("--backup", type=Path, help="backup directory for restore")
    args = parser.parse_args()
    if bool(args.backup) != (args.action == "restore"):
        parser.error("supply --backup only with restore")
    try:
        maintain(args)
    except (OSError, ValueError, KeyError, PatchError) as error:
        print(f"EAT patch check failed. {error}", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())

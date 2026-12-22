#!/bin/sh
# Copyright (C) 2026 Emacsvox contributors
# SPDX-License-Identifier: GPL-2.0-or-later
# Keep shell history, display, audio and multiplexer sockets private.
set -eu
for program in /bin/bash clear python3 tmux screen xvfb-run Xvfb xauth timeout; do
    if ! command -v "$program" >/dev/null 2>&1; then
        echo "Terminal shell tests require $program." >&2
        exit 2
    fi
done
"$1" -Q --batch --eval \
    '(unless (featurep (quote x)) (error "Terminal shell tests need an X11 Emacs"))'

# Use a short path even when the checkout or TMPDIR is long. Unix sockets
# have a small path limit, and Screen reads the path in its startup file.
base=$(mktemp -d /tmp/emacsvox-pty.XXXXXXXX)
trap 'rm -rf -- "$base"' EXIT
case "${EMACSVOX_TEST_TERMINAL:-}" in
    '') adapters="eat eterm ghostel" ;;
    eat|eterm) adapters=$EMACSVOX_TEST_TERMINAL ;;
    ghostel)
        test -n "$GHOSTEL_DIR" || { echo "Set GHOSTEL_DIR for the Ghostel shell tests." >&2; exit 2; }
        adapters=ghostel ;;
    *) echo "Select ADAPTER=eat, eterm or ghostel." >&2; exit 2 ;;
esac
for adapter in $adapters; do
    if [ "$adapter" = ghostel ] && [ -z "$GHOSTEL_DIR" ]; then
        continue
    fi
    home=$base/$adapter
    mkdir -m 700 "$home"
    cp test/terminal/shell.bash "$home/shell.bash"
    env -i PATH="$PATH" HOME="$home" SHELL=/bin/bash LC_ALL=C.UTF-8 \
        TMPDIR="$home" TERM=xterm-256color NO_AT_BRIDGE=1 GDK_BACKEND=x11 \
        TTS_PROGRAM="$PWD/servers/log-null" PULSE_SERVER="unix:$home/no-audio" \
        EMACSVOX_TEST_TERMINAL="$adapter" EMACSVOX_TEST_SHELL_HOME="$home" \
        CORFU_DIR="${CORFU_DIR:-}" \
        EMACSVOX_TERMINAL_SELECTOR="${EMACSVOX_TERMINAL_SELECTOR:-}" \
        EMACSVOX_TEST_DEPS_DIR="$EMACSVOX_TEST_DEPS_DIR" GHOSTEL_DIR="$GHOSTEL_DIR" \
        timeout --kill-after=5s 90s \
        xvfb-run -a -s '-screen 0 1280x800x24 -nolisten tcp' \
        "$1" -Q -l test/run-terminal-tests.el
done

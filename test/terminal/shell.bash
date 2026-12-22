# Copyright (C) 2026 Emacsvox contributors
# SPDX-License-Identifier: GPL-2.0-or-later
# Private interactive Bash startup file for make terminal-shell-test.
PS1='host$ '
HISTFILE=/dev/null
unset PROMPT_COMMAND
set +o history

if [[ $SCENE == completion ]]; then
    complete -W 'pull push' demo
    bind 'set show-all-if-ambiguous on'
fi

wait_for() {
    local i
    for ((i=0; i<300; i++)); do
        [[ -f "$RUN/$1" ]] && return 0
        sleep 0.02
    done
    printf 'Timed out waiting for %s\n' "$1"
    return 1
}

# The lower pane accepts a real Up arrow. Force the upper pane to redraw
# before replying so a background update can consume the key by mistake.
if [[ $1 == recall ]]; then
    stty -echo -icanon min 1 time 0
    printf 'host$ '
    IFS= read -r -s -n 3 key
    case "$key" in
        $'\e[A'|$'\eOA') ;;
        *) echo 'Unexpected key'; exit 1 ;;
    esac
    : > "$RUN/arrow"
    wait_for printed || exit 1
    wait_for observed || exit 1
    printf 'echo current'
    wait_for "done"
    exit
fi

tmux() {
    local extra=()
    if [[ $SCENE == switch ]]; then
        extra=(';' split-window -dv /bin/bash "$HOME/shell.bash" recall)
    fi
    command tmux -S "$RUN/tmux" -f /dev/null new-session -s lab -n work \
        /bin/bash --noprofile --rcfile "$HOME/shell.bash" -i \; \
        set-option -s exit-unattached on \; \
        set-option -g default-command "exec /bin/bash --noprofile --rcfile $HOME/shell.bash -i" \
        "${extra[@]}"
}

screen() {
    {
        echo 'startup_message off'
        echo 'autodetach off'
        echo 'caption always'
        echo "screen -t shell 0 /bin/bash --noprofile --rcfile $HOME/shell.bash -i"
        if [[ $SCENE == windows ]]; then
            echo "screen -t work 1 /bin/bash --noprofile --rcfile $HOME/shell.bash -i"
            echo 'select 0'
        elif [[ $SCENE == switch ]]; then
            echo 'split'
            echo 'focus down'
            echo "screen -t work 1 /bin/bash $HOME/shell.bash recall"
            echo 'focus up'
        fi
    } > "$RUN/screenrc"
    command screen -S lab -c "$RUN/screenrc"
}

fields() {
    printf 'A one\nB sky\n'
    wait_for focus || return
    printf '\033[1A\rB sea\033[1B\r'
    wait_for trigger || return
    printf '\033[2A\rA two\033[2B\r'
    wait_for done
}

repaint() {
    printf 'Earlier row %03d\n' {1..120}
    wait_for start || return
    printf 'Progress 10%%'
    wait_for update || return
    printf '\rProgress 70%%'
    wait_for finish || return
    printf '\rFinished check\n'
}

build() {
    if [[ $SCENE == switch ]]; then
        printf 'Progress 10%%'
        wait_for start || return
        printf '\rProgress 70%%'
        wait_for arrow || return
        printf '\rFinished check\n'
        : > "$RUN/printed"
    else
        echo 'first phase'
        wait_for first || return
        echo 'second phase'
        wait_for second || return
        echo 'final phase'
        wait_for final
    fi
}

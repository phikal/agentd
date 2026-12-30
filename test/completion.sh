#!/usr/bin/env bash
# SPDX-License-Identifier: AGPL-3.0-or-later
set -euo pipefail

root=$(cd "$(dirname "$0")/.." && pwd)
work=$root/_build/completion-test
rm -rf "$work"
mkdir -p "$work/bin" "$work/config" "$work/state" "$work/runtime"

cat > "$work/bin/agentctl" <<'SH'
#!/bin/sh
case $1 in
    providers) printf '%s\n' 'mock  Mock  available' 'openai  OpenAI  unavailable' ;;
    models) printf '%s\n' 'mock-chat' 'mock-reasoning' ;;
    sessions) printf '%s\n' 'abc123  date  mock/model  1 turn  test' ;;
    queue) printf '%s\n' 'run123  running  mock/model  session abc123' ;;
esac
SH
chmod +x "$work/bin/agentctl"

export PATH="$work/bin:$PATH"
export XDG_CONFIG_HOME=$work/config XDG_STATE_HOME=$work/state XDG_RUNTIME_DIR=$work/runtime

bash --noprofile --norc "$root/completions/agentd" <<'BASH'
set -euo pipefail
source "$1"
for command in agentd agentctl; do
    [[ $(complete -p "$command") == 'complete -F '* ]]
done

check()
{
    local expected=$1 function=$2
    shift 2
    COMP_WORDS=("$@")
    COMP_CWORD=$((${#COMP_WORDS[@]} - 1))
    COMP_LINE=${COMP_WORDS[*]}
    COMP_POINT=${#COMP_LINE}
    "$function"
    if [[ " ${COMPREPLY[*]} " != *" $expected "* ]]; then
        printf 'completion for %s: expected %s, got %s\n' \
            "${COMP_WORDS[*]}" "$expected" "${COMPREPLY[*]}" >&2
        return 1
    fi
}

check --new _agentctl_completion agentctl do --n
check --provider _agentd_daemon_completion agentd --p
check mock _agentd_daemon_completion agentd --provider m
check --effort=medium _agentd_daemon_completion agentd --effort=m
check mock-chat _agentd_daemon_completion agentd -p mock --model m
check --model=mock-chat _agentd_daemon_completion agentd --provider=mock --model=m
check --resume _agentctl_completion agentctl shell --r
check --in-process _agentctl_completion agentctl shell --i
check status _agentctl_completion agentctl st
check repl _agentctl_completion agentctl re
check --resume _agentctl_completion agentctl repl --r
check --verbose _agentctl_completion agentctl attach --v
check --json _agentctl_completion agentctl list --j
check kill _agentctl_completion agentctl help k
check --help=plain _agentctl_completion agentctl do --help=p
check --effort=medium _agentctl_completion agentctl do --effort=m
check mock _agentctl_completion agentctl do --provider m
check --provider=mock _agentctl_completion agentctl shell --provider=m
check mock-chat _agentctl_completion agentctl do --provider mock --model m
check --model=mock-chat _agentctl_completion agentctl shell --provider=mock --model=m
check latest _agentctl_completion agentctl do --resume ''
check --resume=abc123 _agentctl_completion agentctl do --resume=a
check run123 _agentctl_completion agentctl attach r
check hold _agentctl_completion agentctl queue h
check run123 _agentctl_completion agentctl queue hold r
check run123 _agentctl_completion agentctl queue edit r
check mock _agentctl_completion agentctl models m

mkdir -p 'a directory'
COMP_WORDS=(agentd a)
COMP_CWORD=1
COMP_LINE='agentd a'
COMP_POINT=${#COMP_LINE}
cd "$XDG_STATE_HOME"
_agentd_daemon_completion
[[ ${COMPREPLY[*]} == 'a directory' ]]
BASH

# bash-completion lazily loads the file named after the command being completed.
for command in agentd agentctl; do
    bash --noprofile --norc "$root/completions/$command" "$command" <<'BASH'
set -euo pipefail
source "$1"
[[ $(complete -p "$2") == 'complete -F '* ]]
BASH
done

#!/bin/bash -x

set -euo pipefail

function usage {
    echo "usage: mic-echo.sh <on|off>"
}

STATUS="${1:-}" && shift || usage

while getopts "h" OPT; do
    case ${OPT} in
    h)
        less $0
        exit 0
        ;;
    esac
done
shift $((OPTIND -1))

if test "${STATUS:-}" = on; then
    pactl load-module module-loopback latency_msec=1
elif test "${STATUS:-}" = off; then
    MODULES=$(pactl list short modules)
    if ! IDX=$(grep module-loopback <<< "${MODULES}" | cut -f1); then
        echo "no loopback loaded; nothing to turn off" >&2
        exit 0
    fi
    pactl unload-module "${IDX}"
else
    usage
    exit ${LINENO}
fi

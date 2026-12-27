#!/bin/bash
# Reapply the xmodmap whenever X's input devices change. X gives a keyboard
# it re-adds (unplugged, or reset by USB) the default keymap, dropping Hyper
# and the other xmodmap bindings; switching back from a text console
# re-enables the devices too.
#
# Polls `xinput list --short` (device names, ids and attachment), since
# `xinput test-xi2` would stream every key press and pointer motion.
#
# usage: xmodmap-reload-on-input-change.sh [XMODMAP-LOAD-ARGS...]
# environment: INTERVAL_SECS (default 5)

set -euo pipefail

INTERVAL_SECS=${INTERVAL_SECS:-5}

# One watcher per display: stumpwm reruns its startup scripts on restart.
LOCK_FILE="${XDG_RUNTIME_DIR:-/tmp}/xmodmap-reload-on-input-change${DISPLAY//[^0-9.]/-}.lock"
exec 9>"${LOCK_FILE}"
if ! flock -n 9; then
    echo "already watching input devices on display ${DISPLAY} (${LOCK_FILE}); not starting another"
    exit 0
fi

LAST_DEVICES=$(xinput list --short)
while sleep "${INTERVAL_SECS}"; do
    if ! DEVICES=$(xinput list --short); then
        echo "xinput list failed on display ${DISPLAY}; stopping"
        exit 1
    fi
    if test "${DEVICES}" != "${LAST_DEVICES}"; then
        echo "input devices changed on display ${DISPLAY}; reloading xmodmap"
        xmodmap-load.sh "$@"
        LAST_DEVICES=${DEVICES}
    fi
done

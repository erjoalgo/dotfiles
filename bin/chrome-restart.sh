#!/bin/bash -x

set -euo pipefail

pgrep -af chrom

SELF_PID=$$

while PIDS=$(pgrep -A -u "${UID}" -af chrom |  grep -v ${SELF_PID}); do
    for PID in $(cut -f1 -d' ' <<< "${PIDS}"); do
        # Chrome's children often exit before their turn comes.
        if ! kill "${PID}" && test -e "/proc/${PID}"; then
            echo "couldn't kill ${PID}; not restarting chrome" >&2
            exit 1
        fi
    done
    sleep 1;
done

chrome.sh

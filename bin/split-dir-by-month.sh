#!/bin/bash

set -euo pipefail

function usage {
    cat <<EOF
usage: $(basename "$0") [-r] [-n MIN_FILES] [DIRECTORY...]

Move the files of each DIRECTORY (default: .) into subdirectories named
after their modification month, such as 2026-03/, when it holds more
than MIN_FILES files (default: 1000).

  -r  also split every directory below each DIRECTORY
  -n  split only directories with more than this many files

Only regular files directly in a directory are moved; subdirectories
and symlinks stay where they are. A file is never overwritten: if its
month directory already has one with the same name, it stays put.
Safe to stop and rerun. Don't run it on files a program expects to
stay where they are.
EOF
}

RECURSIVE=false
MIN_FILES=

while getopts "hrn:" OPT; do
    case ${OPT} in
    r)
        RECURSIVE=true
        ;;
    n)
        MIN_FILES=${OPTARG}
        ;;
    h)
        usage
        exit 0
        ;;
    *)
        usage >&2
        exit 1
        ;;
    esac
done
shift $((OPTIND -1))

if test -n "${MIN_FILES}" && ! [[ "${MIN_FILES}" =~ ^[0-9]+$ ]]; then
    echo "-n takes a number of files, not '${MIN_FILES}'" >&2
    exit 1
fi

if test $# -eq 0; then
    set -- .
fi

function count-files {
    local DIRECTORY=${1}
    find "${DIRECTORY}" -maxdepth 1 -type f -printf '.' | wc -c
}

function count-months {
    local DIRECTORY=${1}
    find "${DIRECTORY}" -maxdepth 1 -type f -printf '%TY-%Tm\n' | sort -u | wc -l
}

function split-by-month {
    local DIRECTORY=${1}
    local MONTH FILE_NAME MONTH_DIRECTORY DESTINATION
    # Two NUL-terminated fields per file, so any file name is safe.
    find "${DIRECTORY}" -maxdepth 1 -type f -printf '%TY-%Tm\0%f\0' |
        while IFS= read -r -d '' MONTH && IFS= read -r -d '' FILE_NAME; do
            MONTH_DIRECTORY="${DIRECTORY}/${MONTH}"
            DESTINATION="${MONTH_DIRECTORY}/${FILE_NAME}"
            if test -e "${DESTINATION}"; then
                echo "not moving ${DIRECTORY}/${FILE_NAME}: ${DESTINATION} exists" >&2
                continue
            fi
            mkdir -p "${MONTH_DIRECTORY}"
            mv -n -- "${DIRECTORY}/${FILE_NAME}" "${MONTH_DIRECTORY}/"
        done
}

function is-crowded {
    local DIRECTORY=${1}
    local MIN_FILES=${2:-1000}
    local FILE_COUNT
    # set -e doesn't apply in a function called as an if condition.
    if ! FILE_COUNT=$(count-files "${DIRECTORY}"); then
        echo "couldn't count the files in ${DIRECTORY}" >&2
        exit 1
    fi
    test "${FILE_COUNT}" -gt "${MIN_FILES}"
}

function split-unless-one-month {
    local DIRECTORY=${1}
    local MONTH_COUNT
    MONTH_COUNT=$(count-months "${DIRECTORY}")
    if test "${MONTH_COUNT}" -le 1; then
        # Splitting would move everything into one subdirectory, and a
        # rerun with -r would then nest it again inside that one.
        echo "not splitting ${DIRECTORY}: its files are all from one month" >&2
        return
    fi
    echo "splitting ${DIRECTORY}: files from ${MONTH_COUNT} months"
    split-by-month "${DIRECTORY}"
}

for TOP_DIRECTORY in "$@"; do
    if ! test -d "${TOP_DIRECTORY}"; then
        echo "not a directory: ${TOP_DIRECTORY}" >&2
        exit 1
    fi
    if test "${RECURSIVE}" = false; then
        if is-crowded "${TOP_DIRECTORY}" "${MIN_FILES}"; then
            split-unless-one-month "${TOP_DIRECTORY}"
        fi
        continue
    fi
    # Listed up front, so the month directories created along the way
    # aren't visited.
    mapfile -d '' -t DIRECTORIES < <(find "${TOP_DIRECTORY}" -type d -print0)
    if ! wait $!; then
        echo "couldn't list every directory under ${TOP_DIRECTORY}" >&2
        exit 1
    fi
    for DIRECTORY in "${DIRECTORIES[@]}"; do
        # Directories below the limit are skipped without a message:
        # they're most of them, and listing each would bury the splits.
        if is-crowded "${DIRECTORY}" "${MIN_FILES}"; then
            split-unless-one-month "${DIRECTORY}"
        fi
    done
done

# Local Variables:
# mode: sh-mode
# End:

#!/bin/bash

set -euo pipefail

function usage {
    cat <<EOF
usage: $(basename "$0") [-r] [-n MIN_FILES] [-m MIN_MONTHS] [DIRECTORY...]

Move the files of each DIRECTORY (default: .) into subdirectories named
after their modification month, such as 2026-03/, when it holds more
than MIN_FILES files (default: 1000) from more than MIN_MONTHS months
(default: 1).

  -r  also split every directory below each DIRECTORY
  -n  split only directories with more than this many files
  -m  split only directories whose files span more than this many months

Only regular files directly in a directory are moved; subdirectories
and symlinks stay where they are. A file is never overwritten: if its
month directory already has one with the same name, it stays put.
Safe to stop and rerun. Don't run it on files a program expects to
stay where they are.
EOF
}

RECURSIVE=false
MIN_FILES=
MIN_MONTHS=

while getopts "hrn:m:" OPT; do
    case ${OPT} in
    r)
        RECURSIVE=true
        ;;
    n)
        MIN_FILES=${OPTARG}
        ;;
    m)
        MIN_MONTHS=${OPTARG}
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

if test -n "${MIN_MONTHS}" && ! [[ "${MIN_MONTHS}" =~ ^[0-9]+$ ]]; then
    echo "-m takes a number of months, not '${MIN_MONTHS}'" >&2
    exit 1
fi

if test $# -eq 0; then
    set -- .
fi

function count-files {
    local DIRECTORY=${1}
    find "${DIRECTORY}" -maxdepth 1 -type f -printf '.' | wc -c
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

function split-by-month {
    local DIRECTORY=${1}
    local MIN_MONTHS=${2:-1}
    local FILE_FIELDS FILE_COUNT MONTH_LIST MONTH FILE_NAME MONTH_DIRECTORY DESTINATION INDEX
    local -A MONTHS=()
    local -A MOVED_COUNTS=()
    # Two NUL-terminated fields per file, month then name, so any file
    # name is safe. Read once and used for both passes.
    mapfile -d '' -t FILE_FIELDS < <(find "${DIRECTORY}" -maxdepth 1 -type f -printf '%TY-%Tm\0%f\0')
    if ! wait $!; then
        echo "couldn't list the files in ${DIRECTORY}" >&2
        exit 1
    fi

    for ((INDEX = 0; INDEX < ${#FILE_FIELDS[@]}; INDEX += 2)); do
        MONTH=${FILE_FIELDS[INDEX]}
        MONTHS[${MONTH}]=1
    done
    FILE_COUNT=$((${#FILE_FIELDS[@]} / 2))
    if test "${#MONTHS[@]}" -le "${MIN_MONTHS}"; then
        # With the default of 1, this keeps a rerun with -r from nesting
        # a month directory inside another of the same name.
        # Month keys are YYYY-MM, so word splitting and sort are safe here.
        MONTH_LIST=$(printf '%s\n' "${!MONTHS[@]}" | sort | tr '\n' ' ')
        echo "not splitting ${DIRECTORY}: its ${FILE_COUNT} files span only ${#MONTHS[@]} month(s): ${MONTH_LIST% }" >&2
        return
    fi

    echo "splitting ${DIRECTORY}: ${FILE_COUNT} files from ${#MONTHS[@]} months"
    for ((INDEX = 0; INDEX < ${#FILE_FIELDS[@]}; INDEX += 2)); do
        MONTH=${FILE_FIELDS[INDEX]}
        FILE_NAME=${FILE_FIELDS[INDEX + 1]}
        MONTH_DIRECTORY="${DIRECTORY}/${MONTH}"
        DESTINATION="${MONTH_DIRECTORY}/${FILE_NAME}"
        if test -e "${DESTINATION}"; then
            echo "not moving ${DIRECTORY}/${FILE_NAME}: ${DESTINATION} exists" >&2
            continue
        fi
        mkdir -p "${MONTH_DIRECTORY}"
        mv -n -- "${DIRECTORY}/${FILE_NAME}" "${MONTH_DIRECTORY}/"
        MOVED_COUNTS[${MONTH}]=$((${MOVED_COUNTS[${MONTH}]:-0} + 1))
    done

    if test "${#MOVED_COUNTS[@]}" -eq 0; then
        echo "nothing moved in ${DIRECTORY}" >&2
        return
    fi
    echo "moved into month directories of ${DIRECTORY}/:"
    # Month keys are YYYY-MM, so word splitting and sort are safe here.
    for MONTH in $(printf '%s\n' "${!MOVED_COUNTS[@]}" | sort); do
        echo "  ${MONTH}: ${MOVED_COUNTS[${MONTH}]} files"
    done
}

for TOP_DIRECTORY in "$@"; do
    if ! test -d "${TOP_DIRECTORY}"; then
        echo "not a directory: ${TOP_DIRECTORY}" >&2
        exit 1
    fi
    if test "${RECURSIVE}" = false; then
        if is-crowded "${TOP_DIRECTORY}" "${MIN_FILES}"; then
            split-by-month "${TOP_DIRECTORY}" "${MIN_MONTHS}"
        else
            echo "not splitting ${TOP_DIRECTORY}: too few files directly in it (see -n; -r checks subdirectories)" >&2
        fi
        continue
    fi
    # -depth visits a directory after the subdirectories find read from
    # it, so the month directories a split creates aren't visited.
    find "${TOP_DIRECTORY}" -depth -type d -print0 | {
        FOUND_CROWDED=false
        while IFS= read -r -d '' DIRECTORY; do
            # Directories below the limit are skipped without a message:
            # they're most of them, and listing each would bury the splits.
            if is-crowded "${DIRECTORY}" "${MIN_FILES}"; then
                FOUND_CROWDED=true
                split-by-month "${DIRECTORY}" "${MIN_MONTHS}"
            fi
        done
        if test "${FOUND_CROWDED}" = false; then
            echo "not splitting anything under ${TOP_DIRECTORY}: no directory has enough files (see -n)" >&2
        fi
    }
done

# Local Variables:
# mode: sh-mode
# End:

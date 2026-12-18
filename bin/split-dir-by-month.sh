#!/bin/bash

set -euo pipefail

function usage {
    cat <<EOF
usage: $(basename "$0") [-r] [-n MIN_FILES] [-m MIN_MONTHS] [-d name|exif] [DIRECTORY...]

Move the files of each DIRECTORY (default: .) into subdirectories named
after their modification month, such as 2026-03/, when it holds more
than MIN_FILES files (default: 1000) from more than MIN_MONTHS months
(default: 1).

  -r  also split every directory below each DIRECTORY
  -n  split only directories with more than this many files
  -m  split only directories whose files span more than this many months
  -d  first set each file's modification date from when it was taken:
      name: from the date in its name, for names that match one of
            NAME_DATE_PATTERNS (in the script)
      exif: from its EXIF or video metadata (needs exiftool, from the
            libimage-exiftool-perl package)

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
DATE_SOURCE=

while getopts "hrn:m:d:" OPT; do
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
    d)
        DATE_SOURCE=${OPTARG}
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

case "${DATE_SOURCE}" in
    ""|name)
        ;;
    exif)
        if ! command -v exiftool > /dev/null; then
            echo "-d exif needs exiftool: apt-get install libimage-exiftool-perl" >&2
            exit 1
        fi
        ;;
    *)
        echo "-d takes 'name' or 'exif', not '${DATE_SOURCE}'" >&2
        exit 1
        ;;
esac

if test $# -eq 0; then
    set -- .
fi

# Dates in file names that -d name recognizes. Each entry is the
# timezone of the time in the name (local, UTC, ...), a space, then an
# extended regex whose first six groups are the year, month, day, hour,
# minute and second. Add an entry to recognize another naming scheme;
# the first one that matches wins.
NAME_DATE_PATTERNS=(
    # Pixel camera, in UTC: PXL_20240302_230536230.jpg, PXL_..._2.MP.jpg
    'UTC ^PXL_([0-9]{4})([0-9]{2})([0-9]{2})_([0-9]{2})([0-9]{2})([0-9]{2})'
    # Android camera apps, in local time: IMG_20240302_230536.jpg,
    # VID_20240302_230536.mp4, IMG_20240302_230536_123.jpg
    'local ^IMG_([0-9]{4})([0-9]{2})([0-9]{2})_([0-9]{2})([0-9]{2})([0-9]{2})'
    'local ^VID_([0-9]{4})([0-9]{2})([0-9]{2})_([0-9]{2})([0-9]{2})([0-9]{2})'
)

function date-from-name {
    local FILE_NAME=${1}
    local PATTERN_ENTRY TIMEZONE REGEX DATE_TEXT
    for PATTERN_ENTRY in "${NAME_DATE_PATTERNS[@]}"; do
        TIMEZONE=${PATTERN_ENTRY%% *}
        REGEX=${PATTERN_ENTRY#* }
        if [[ "${FILE_NAME}" =~ ${REGEX} ]]; then
            DATE_TEXT="${BASH_REMATCH[1]}-${BASH_REMATCH[2]}-${BASH_REMATCH[3]}"
            DATE_TEXT+=" ${BASH_REMATCH[4]}:${BASH_REMATCH[5]}:${BASH_REMATCH[6]}"
            if test "${TIMEZONE}" != local; then
                DATE_TEXT+=" ${TIMEZONE}"
            fi
            echo "${DATE_TEXT}"
            return 0
        fi
    done
    return 1
}

function fix-dates-from-names {
    local DIRECTORY=${1}
    local FILE_NAMES FILE_NAME FILE_DATE
    local FIXED_COUNT=0 UNMATCHED_COUNT=0 REJECTED_COUNT=0
    mapfile -d '' -t FILE_NAMES < <(find "${DIRECTORY}" -maxdepth 1 -type f -printf '%f\0')
    if ! wait $!; then
        echo "couldn't list the files in ${DIRECTORY}" >&2
        exit 1
    fi
    for FILE_NAME in "${FILE_NAMES[@]}"; do
        if ! FILE_DATE=$(date-from-name "${FILE_NAME}"); then
            UNMATCHED_COUNT=$((UNMATCHED_COUNT + 1))
            continue
        fi
        # A name that only looks like it holds a date, such as month 13,
        # is skipped: that file keeps its date.
        if ! date -d "${FILE_DATE}" > /dev/null; then
            echo "not dating ${DIRECTORY}/${FILE_NAME}: '${FILE_DATE}' isn't a valid date" >&2
            REJECTED_COUNT=$((REJECTED_COUNT + 1))
            continue
        fi
        # With a valid date, a failure is about the file or filesystem,
        # such as no permission to set times, and would likely repeat for
        # the rest: stop at the first, after touch's own error.
        if ! touch -m -d "${FILE_DATE}" -- "${DIRECTORY}/${FILE_NAME}"; then
            echo "couldn't set the date of ${DIRECTORY}/${FILE_NAME}; stopping before changing any more" >&2
            exit 1
        fi
        FIXED_COUNT=$((FIXED_COUNT + 1))
    done
    echo "dated ${FIXED_COUNT} files in ${DIRECTORY} from their names;" \
         "${UNMATCHED_COUNT} names matched no pattern, ${REJECTED_COUNT} had an invalid date"
}

function fix-dates-from-exif {
    local DIRECTORY=${1}
    local EXIFTOOL_STATUS=0
    echo "dating files in ${DIRECTORY} from their metadata:"
    # DateTimeOriginal is when a photo was taken, so it wins over
    # CreateDate, which videos have instead. Video times are in UTC.
    # Files with neither fail the -if and keep their date; exiftool's
    # summary counts them. A directory holds no subdirectory's files
    # here: exiftool only recurses with -r.
    exiftool -m -api QuickTimeUTC -if '$DateTimeOriginal or $CreateDate' \
             '-FileModifyDate<CreateDate' '-FileModifyDate<DateTimeOriginal' \
             "${DIRECTORY}" || EXIFTOOL_STATUS=$?
    # exiftool exits 2 when every file failed the -if: no file has a date.
    if test "${EXIFTOOL_STATUS}" -eq 2; then
        echo "no file in ${DIRECTORY} has a date in its metadata; dates unchanged" >&2
    elif test "${EXIFTOOL_STATUS}" -ne 0; then
        echo "exiftool failed to date the files in ${DIRECTORY}" >&2
        exit 1
    fi
}

function fix-dates {
    local DIRECTORY=${1}
    local DATE_SOURCE=${2}
    if test "${DATE_SOURCE}" = name; then
        fix-dates-from-names "${DIRECTORY}"
    elif test "${DATE_SOURCE}" = exif; then
        fix-dates-from-exif "${DIRECTORY}"
    fi
}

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
            fix-dates "${TOP_DIRECTORY}" "${DATE_SOURCE}"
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
                fix-dates "${DIRECTORY}" "${DATE_SOURCE}"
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

#!/bin/bash -x

set -euo pipefail

ADB_CMD=(adb)
FIND_CMD=(find)

# Without -p, pull from each of these that the device has.
DEFAULT_PULL_PATHS=(sdcard/DCIM/Camera "sdcard/DCIM/Ruko Pro")
PULL_PATHS=()
EXTS=jpg,jpeg,mp4
SAVE_HOME=${ANDROID_MEDIA_HOME:-}

while getopts "s:p:e:nh" OPT; do
    case ${OPT} in
        p)
            PULL_PATHS+=("${OPTARG}")
            ;;
        s)
            DEVICE_ID=${OPTARG}
            ;;
        e)
            EXTS=${OPTARG}
            ;;
        n)
            # test mode
            NO_PULL=true
            ;;
        d)
            SAVE_HOME=${OPTARG}
            ;;
        h)
            # example to pull videos and images:
            # android-find-pull-rm.sh sdcard/DCIM -name "'*mp4'" -o -name "'*jpg'"
            less $0
            exit 0
            ;;
    esac
done
shift $((OPTIND -1))


for EXT in $(sed 's/,/ /g' <<< ${EXTS}); do
    FIND_CMD+=("-iname")
    FIND_CMD+=("*.${EXT}")
    FIND_CMD+=("-o")
done
unset FIND_CMD[-1] # remove the last -o

if test -z "${DEVICE_ID:-}"; then
    DEVICE_ID=$(adb shell getprop ro.serialno)
fi
ADB_CMD+=("-s" "${DEVICE_ID}")

test -d "${SAVE_HOME}"
SAVE_DIR="${SAVE_HOME}/${DEVICE_ID}"
mkdir -p "${SAVE_DIR}"
cd "${SAVE_DIR}"

"${ADB_CMD[@]}" shell command -v find

if test ${#PULL_PATHS[@]} = 0; then
    for DEFAULT_PATH in "${DEFAULT_PULL_PATHS[@]}"; do
        # adb shell joins its arguments into one command line for the
        # device's shell, so quote paths there for names like "Ruko Pro".
        if "${ADB_CMD[@]}" shell test -d "$(printf %q "${DEFAULT_PATH}")"; then
            PULL_PATHS+=("${DEFAULT_PATH}")
        else
            # Not every phone has every app's folder.
            echo "skipping ${DEFAULT_PATH}: not on ${DEVICE_ID}"
        fi
    done
    if test ${#PULL_PATHS[@]} = 0; then
        echo "none of the default folders are on ${DEVICE_ID}: ${DEFAULT_PULL_PATHS[*]}"
        exit ${LINENO}
    fi
fi

QUOTED_PATHS=()
for PULL_PATH in "${PULL_PATHS[@]}"; do
    QUOTED_PATHS+=("$(printf %q "${PULL_PATH}")")
done
FIND_CMD=("${FIND_CMD[0]}" "${QUOTED_PATHS[@]}" "${FIND_CMD[@]:1}")

if test -z "${NO_PULL:-}"; then
    PULL=(xargs -d '\n' -n1 "$(which adb-pull-rm.sh)")
else
    PULL=(cat)
fi

"${ADB_CMD[@]}" shell "${FIND_CMD[@]}" | "${PULL[@]}"

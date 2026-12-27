#!/bin/bash -x

set -euo pipefail

while getopts "hdp:" OPT; do
    case ${OPT} in
    d)
        STATUS=$(lpstat -p -d)
        if ! PRINTER=$(grep -Po '(?<=system default destination: ).*' <<< "${STATUS}"); then
            echo "no default printer" >&2
            exit 1
        fi
        ;;
    p)
        PRINTER=${OPTARG}
        ;;
    h)
        less "$0"
        exit 0
        ;;
    *)
        echo "unrecognized flag: ${OPT}" && exit ${LINENO}
        ;;
    esac
done
shift $((OPTIND -1))

PDF=${1} && shift

if test -z "${PRINTER:-}"; then
    STATUS=$(lpstat -t)
    if ! PRINTERS=$(grep -Po "^[^ ]+?(?= accepting requests)" <<< "${STATUS}"); then
        echo "no printers accepting requests" >&2
        exit 1
    fi
    echo "${PRINTERS}" 1>&2
    select PRINTER in ${PRINTERS}; do
        break
    done
fi


lpr "${PDF}" -P "${PRINTER}" -o outputorder=reverse

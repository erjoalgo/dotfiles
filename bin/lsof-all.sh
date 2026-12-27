#!/bin/bash -x

set -euo pipefail

TARGET=${1} && shift

sudo lsof "${TARGET}" || true
# fuser exits 1 both when nothing uses the target and on errors.
if ! sudo fuser -vm "${TARGET}"; then
    echo "fuser listed no processes using ${TARGET}" >&2
fi
sudo losetup -la

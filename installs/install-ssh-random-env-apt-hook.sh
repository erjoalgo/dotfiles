#!/bin/bash -x

set -euo pipefail

cd $(dirname "${BASH_SOURCE[0]}")

HOOK=$(realpath ../bin/ssh-random-env-apt-hook)

sudo tee /etc/apt/apt.conf.d/80ssh-random-env >/dev/null <<EOF
// Rebuild the patched ssh when an openssh-client upgrade replaces it.
DPkg::Post-Invoke { "${HOOK} $(whoami)"; };
EOF

sudo apt-config dump | grep -F "${HOOK}"

# Don't wait for the next dpkg run to patch ssh.
sudo "${HOOK}" -v "$(whoami)"

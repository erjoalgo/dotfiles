#!/bin/bash -x

set -euo pipefail

cd "$(realpath $(dirname "${BASH_SOURCE[0]}"))"

source ~/.venv/bin/activate
pip install ../bin/irremote

# fail here: a failed substitution inside the heredoc would not trip set -e
IRREMOTE=$(which irremote)

install-systemd-service.sh ir <<EOF
[Unit]
Description=Run the IR/RF http service

[Service]
ExecStart=${IRREMOTE}  --port 2727 -d $(realpath ~/.config/ir-buttons/)
Restart=always
RestartSec=5
Environment=PATH=$PATH:$(realpath $(pwd)/../bin)

[Install]
WantedBy=multi-user.target
EOF

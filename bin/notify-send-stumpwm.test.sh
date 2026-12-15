#!/bin/bash
set -euo pipefail
work="$(mktemp -d)"
mkdir "$work/bin"
cat >"$work/bin/x-service-curl" <<'EOF'
#!/bin/bash
printf '%s|' "$@" >>"$X_LOG"; echo >>"$X_LOG"
EOF
chmod +x "$work/bin/x-service-curl"
ln -s "$(cd "$(dirname "$0")" && pwd)/notify-send-stumpwm" "$work/bin/notify-send"
export X_LOG="$work/log" PATH="$work/bin:$PATH"
notify-send "sum" "body"
notify-send -u critical "crit"
notify-send -h string:color:green -t 5 "green"
notify-send -u critical -h string:color:magenta "both"
! notify-send -u low 2>/dev/null
cat "$work/log"
expected='/notify|-d|sum
body|
/notify|-d|crit|-H|STUMPWM-MESSAGE-COLOR:red|
/notify|-d|green|-H|STUMPWM-MESSAGE-COLOR:green|
/notify|-d|both|-H|STUMPWM-MESSAGE-COLOR:magenta|'
[ "$(cat "$work/log")" = "$expected" ] && echo PASS || { echo FAIL; exit 1; }

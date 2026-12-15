#!/bin/bash
# Checks notify-send-stumpwm's -m mode and its notify-send mode against a
# fake x-service-curl.
set -euo pipefail

bin_dir="$(dirname "$(readlink -f "$0")")"
work="$(mktemp -d)"
trap 'rm -rf "$work"' EXIT
cat >"$work/x-service-curl" <<'EOF'
#!/bin/bash
# A newline in an argument is written as \n, so each call stays one line.
printf '%s|' "${@//$'\n'/\\n}" >>"$CALLS"
echo >>"$CALLS"
EOF
chmod +x "$work/x-service-curl"
export PATH="$work:$PATH"
export CALLS="$work/calls"

check() {
    local expected="$1"
    local actual
    actual="$(tail -n1 "$CALLS")"
    if [ "$actual" != "$expected" ]; then
        echo "FAIL: expected '$expected', got '$actual'" >&2
        exit 1
    fi
}

"$bin_dir/notify-send-stumpwm" -m "hello world" -c green
check "/notify|-d|hello world|-H|STUMPWM-MESSAGE-COLOR:green|"

"$bin_dir/notify-send-stumpwm" -m "plain"
check "/notify|-d|plain|"

"$bin_dir/notify-send" "Summary only"
check "/notify|-d|Summary only|"

"$bin_dir/notify-send" -a app -t 5000 --icon=dialog "MR review" "body text"
check "/notify|-d|MR review\\nbody text|"

"$bin_dir/notify-send" -u critical "Down" "server unreachable"
check "/notify|-d|Down\\nserver unreachable|-H|STUMPWM-MESSAGE-COLOR:red|"

"$bin_dir/notify-send" --urgency=critical -- "-dashed"
check "/notify|-d|-dashed|-H|STUMPWM-MESSAGE-COLOR:red|"

if "$bin_dir/notify-send" -u low 2>"$work/err"; then
    echo "FAIL: no summary accepted" >&2
    exit 1
fi

echo PASS

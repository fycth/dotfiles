#!/usr/bin/env bash

set -u

usage() {
    cat <<'EOF'
Usage:
  whoisat <port>

Show detailed information about the process listening on a TCP port.

Examples:
  whoisat 8080
  sudo whoisat 8080

EOF
}

# ─────────────────────────────────────────────
# Arguments
# ─────────────────────────────────────────────

if [[ $# -eq 0 ]]; then
    usage
    exit 0
fi

if [[ $# -ne 1 ]]; then
    echo "Error: expected exactly one port." >&2
    usage >&2
    exit 2
fi

PORT="$1"

if ! [[ "$PORT" =~ ^[0-9]+$ ]] || (( PORT < 1 || PORT > 65535 )); then
    echo "Error: invalid port: $PORT" >&2
    exit 2
fi

# ─────────────────────────────────────────────
# Ensure we're root
# ─────────────────────────────────────────────

if [[ $EUID -ne 0 ]]; then
    if ! command -v sudo >/dev/null 2>&1; then
        echo "Error: this script needs root privileges and sudo is not available." >&2
        exit 1
    fi

    exec sudo "$0" "$@"
fi

# ─────────────────────────────────────────────
# Find listener
# ─────────────────────────────────────────────

line=$(ss -ltnp "sport = :$PORT" 2>/dev/null | awk 'NR > 1 && /LISTEN/ { print; exit }')

if [[ -z "$line" ]]; then
    echo "Nothing is listening on TCP port $PORT."
    exit 1
fi

# Extract PID from:
# users:(("server",pid=260082,fd=11))
PID=$(grep -oE 'pid=[0-9]+' <<< "$line" | head -1 | cut -d= -f2)

if [[ -z "$PID" ]]; then
    echo "A listener was found, but its PID could not be determined."
    echo
    echo "$line"
    exit 1
fi

PROC="/proc/$PID"

if [[ ! -d "$PROC" ]]; then
    echo "Process $PID disappeared while inspecting it."
    exit 1
fi

# ─────────────────────────────────────────────
# Gather information
# ─────────────────────────────────────────────

BINARY=$(readlink -f "$PROC/exe" 2>/dev/null || echo "N/A")
CWD=$(readlink -f "$PROC/cwd" 2>/dev/null || echo "N/A")

USER=$(ps -p "$PID" -o user= 2>/dev/null | xargs)
STARTED=$(ps -p "$PID" -o lstart= 2>/dev/null | xargs)
UPTIME=$(ps -p "$PID" -o etime= 2>/dev/null | xargs)
PPID=$(ps -p "$PID" -o ppid= 2>/dev/null | xargs)
CMD=$(tr '\0' ' ' < "$PROC/cmdline" 2>/dev/null | sed 's/[[:space:]]*$//')

NAME=$(ps -p "$PID" -o comm= 2>/dev/null | xargs)

if [[ -z "$CMD" ]]; then
    CMD="$BINARY"
fi

# Parent information
if [[ -n "$PPID" && "$PPID" != "0" ]]; then
    PARENT_CMD=$(ps -p "$PPID" -o args= 2>/dev/null | xargs)
else
    PARENT_CMD=""
fi

# ─────────────────────────────────────────────
# Display
# ─────────────────────────────────────────────

echo
echo "════════════════════════════════════════════════════════════"
echo "  Listener information"
echo "════════════════════════════════════════════════════════════"
echo
printf "  %-18s %s\n" "Port:"          "TCP/$PORT"
printf "  %-18s %s\n" "PID:"           "$PID"
printf "  %-18s %s\n" "Process:"       "$NAME"
printf "  %-18s %s\n" "User:"          "$USER"
printf "  %-18s %s\n" "Started:"       "$STARTED"
printf "  %-18s %s\n" "Running for:"   "$UPTIME"
printf "  %-18s %s\n" "Binary:"        "$BINARY"
printf "  %-18s %s\n" "Working dir:"   "$CWD"
printf "  %-18s %s\n" "Parent PID:"    "$PPID"

if [[ -n "$PARENT_CMD" ]]; then
    printf "  %-18s %s\n" "Parent command:" "$PARENT_CMD"
fi

echo
echo "  Command:"
echo "    $CMD"

echo
echo "  Socket:"
echo "    $line"

echo
echo "════════════════════════════════════════════════════════════"
echo


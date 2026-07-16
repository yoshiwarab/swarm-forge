#!/usr/bin/env zsh
set -euo pipefail

if [[ $# -lt 2 ]]; then
  echo "Usage: swarm-cleanup.sh <project-root-or-tmux-socket> <window-ids-file> [legacy-session ...]" >&2
  exit 1
fi

RUNTIME_ROOT_OR_SOCKET="$1"
WINDOW_IDS_FILE="$2"
TERMINAL_BACKEND="${SWARMFORGE_TERMINAL_BACKEND:-terminal-app}"
WORKING_DIR="$(cd "$(dirname "$WINDOW_IDS_FILE")/.." && pwd)"
SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
shift
shift

has_command() {
  command -v "$1" &>/dev/null
}

source "$SCRIPT_DIR/swarm-terminal-adapter.sh"
load_terminal_backend "$TERMINAL_BACKEND"

if has_command bb; then
  bb "$SCRIPT_DIR/stop_handoff_daemon.bb" "$WORKING_DIR" 2>/dev/null || true
else
  DAEMON_PID_FILE="$WORKING_DIR/.swarmforge/daemon/handoffd.pid"
  if [[ -f "$DAEMON_PID_FILE" ]]; then
    daemon_pid="$(< "$DAEMON_PID_FILE")"
    if [[ "$daemon_pid" == <-> ]]; then
      kill -TERM "$daemon_pid" 2>/dev/null || true
    fi
    rm -f "$DAEMON_PID_FILE"
  fi
fi

runtime_stop_failed=0
if [[ -f "$RUNTIME_ROOT_OR_SOCKET/.swarmforge/runtime.edn" ]]; then
  if ! bb "$SCRIPT_DIR/swarm-runtime.bb" stop "$RUNTIME_ROOT_OR_SOCKET"; then
    runtime_stop_failed=1
  fi
else
  bb "$SCRIPT_DIR/swarm-runtime.bb" stop-roles "$RUNTIME_ROOT_OR_SOCKET" "$@" 2>/dev/null || true
fi

sleep 1

if [[ -f "$WINDOW_IDS_FILE" ]]; then
  while IFS= read -r window_id; do
    [[ -n "$window_id" ]] || continue
    terminal_close_window "$window_id"
  done < "$WINDOW_IDS_FILE"
fi

if (( runtime_stop_failed )); then
  echo "Failed to stop the SwarmForge runtime at $RUNTIME_ROOT_OR_SOCKET." >&2
  exit 1
fi

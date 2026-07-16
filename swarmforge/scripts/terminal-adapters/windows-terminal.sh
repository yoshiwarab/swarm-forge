#!/usr/bin/env zsh

terminal_backend_label() {
  echo "Windows Terminal"
}

terminal_backend_can_open_sessions() {
  return 0
}

terminal_backend_tracks_windows() {
  return 1
}

terminal_window_exists() {
  return 1
}

terminal_open_session() {
  local session="$1"
  local title="$2"
  local attach_command="$4"

  wt.exe -w new --title "$title" wsl.exe -e bash -lc \
    "$attach_command"
}

terminal_close_window() {
  return 0
}

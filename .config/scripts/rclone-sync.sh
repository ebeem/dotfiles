#!/usr/bin/env bash
set -euo pipefail

exec 200>/tmp/gdrive_sync.lock
flock -n 200 || exit 0

LOG_FILE="$HOME/.local/state/google-drive-sync.log"

/usr/bin/rclone sync "$HOME/google-drive" gdrive: \
    --log-file="$LOG_FILE" \
    --log-level=NOTICE

#!/bin/sh
# initializeCommand: runs on the host before the container is created.
# Usage: initialize.sh CREDS_DIR
set -eu

creds=$1

# Docker won't start a container whose env file is missing, and its own error
# doesn't say what to do.
if [ ! -f "$creds/env" ]; then
    echo "No credentials file at $creds/env. Create it, even empty:" >&2
    echo "  mkdir -m 700 -p $creds && touch $creds/env" >&2
    exit 1
fi

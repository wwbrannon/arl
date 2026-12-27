#!/bin/sh
# onCreateCommand: clone mode's clone, from the agent-sandbox template. Runs in
# the container. In shared mode (no /host mount) it does nothing.
#
# When the workspace volume is empty, it clones the project's checked-out branch
# from /host, with /host as the remote "host" and the project's own origin, if
# any, as "origin". A clone it made before (remote host is /host) is kept;
# anything else there stops it. That guards against accidents, not against an
# agent that set one up in shared mode, so remove the volume when switching a
# project from shared to clone mode.
set -u

mountpoint -q /host || exit 0

W=/home/agent/workspace
stray="Clone mode found something in $W other than its own clone, perhaps left there in shared mode: remove the volume (docker volume ls shows it as <devcontainerId>-workspace) and rebuild"

if [ -e "$W/.git" ]; then
    [ "$(git -C "$W" remote get-url host 2>/dev/null)" = /host ] || { echo "$stray" >&2; exit 1; }
    exit 0
fi

[ -w "$W" ] || {
    echo "Clone mode can not write $W: the image predates clone mode, which needs one with an empty, agent-owned $W (v2.0.0 or later)" >&2
    exit 1
}
[ -z "$(ls -A "$W")" ] || { echo "$stray" >&2; exit 1; }
git -C /host rev-parse --git-dir >/dev/null || {
    echo 'Clone mode needs the project to be a git repository that git here can use, and git refused it (above). A git worktree, whose .git is a file pointing outside the project, is one way that happens; a project owned by another user is another' >&2
    exit 1
}
git clone --quiet --origin host /host "$W" || exit 1
if url=$(git -C /host remote get-url origin 2>/dev/null); then
    git -C "$W" remote add origin "$url"
fi

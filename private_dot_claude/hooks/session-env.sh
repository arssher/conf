#!/bin/sh
#
# SessionStart hook: puts the sudo wrapper back at the front of PATH for every
# shell command Claude Code runs. ~/.sh_env does that already, when CLAUDECODE
# is set, but it does not last: each command first sources a snapshot of the
# shell taken when the session started, and the snapshot exports the PATH it
# captured -- in a shell without CLAUDECODE, so without the wrapper. .zshenv
# runs before the snapshot, and loses to it.
#
# CLAUDE_ENV_FILE is Claude Code's documented way round that: a SessionStart
# hook appends shell code to the file named there, and that code runs before
# each command, in the same shell and after the snapshot. So the line written
# here calls ~/.sh_env's own function rather than repeating its logic; it is
# defined in that shell by then, and does nothing outside Claude Code's shells
# or when the entry is already first. Written as an if, so a shell without the
# function still returns 0: what this file holds runs ahead of the command.
#
# SessionStart fires on startup, resume, clear and compact alike, and each may
# hand over a fresh file; appending the same line twice is harmless. Nothing
# goes to stdout, which Claude Code would add to the session's context.

[ -n "${CLAUDE_ENV_FILE:-}" ] || exit 0

printf '%s\n' \
    'if command -v sh_env_claude_path >/dev/null 2>&1; then sh_env_claude_path; fi' \
    >> "$CLAUDE_ENV_FILE"

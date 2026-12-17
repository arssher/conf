#!/bin/sh
#
# Tells a running session when its instruction files have changed on disk
# since it loaded them. Claude Code reads CLAUDE.md, its rules and AGENTS.md at
# launch and not again, so an edit -- an apply of a new duet, say -- would
# otherwise reach only new sessions.
#
# One script, two hooks, by its argument:
#   start   SessionStart: touches the session's stamp. Every source -- a new
#           session, a resume, /clear, a compaction -- loads the files afresh.
#   prompt  UserPromptSubmit: lists the instruction files newer than the
#           stamp. If any, it prints a note, which Claude Code adds to the
#           session's context, and touches the stamp, so each change is told
#           once. A session that began before this hook has no stamp: it gets
#           one, and no note.
#
# On a prompt only, not on tool calls: each check is a process start, about
# 20 ms, and a session working on its own catches up at the next prompt.
#
# The files are those of the reread skill (skills/rr): managed, user and user
# rules, and the project's, from its directory up to /. A nested CLAUDE.md
# loaded later, an @import and an added directory's files go unwatched.
# Stamps live in $TMPDIR, by session id; a reboot clears them, and a resumed
# session makes a new one.

mode=$1
id=$(sed -n 's/.*"session_id" *: *"\([^"]*\)".*/\1/p' | head -n 1)
[ -n "$id" ] || exit 0
dir=${TMPDIR:-/tmp}/claude-instructions
stamp=$dir/$id
mkdir -p "$dir" || exit 0

if [ "$mode" = start ] || [ ! -e "$stamp" ]; then
    touch "$stamp"
    exit 0
fi

conf=${CLAUDE_CONFIG_DIR:-$HOME/.claude}
d=${CLAUDE_PROJECT_DIR:-$PWD}
set -- "/Library/Application Support/ClaudeCode/CLAUDE.md" \
    /etc/claude-code/CLAUDE.md "$conf/CLAUDE.md" "$conf/rules" "$d/.claude/rules"
while :; do
    set -- "$@" "$d/CLAUDE.md" "$d/CLAUDE.local.md" "$d/.claude/CLAUDE.md" "$d/AGENTS.md"
    [ "$d" = / ] && break
    d=${d%/*}
    [ -n "$d" ] || d=/
done
# sort -u: walking up from a project under $HOME names $HOME/.claude/CLAUDE.md
# again, as the project's .claude/CLAUDE.md there.
changed=$(find "$@" -name '*.md' -newer "$stamp" 2>/dev/null | sort -u)
[ -n "$changed" ] || exit 0
touch "$stamp"
printf '%s\n%s\n%s\n' \
    'Instruction files changed on disk since this session loaded them:' \
    "$changed" \
    'Re-read them fresh from disk and follow their current text: where it differs from your copy, it replaces it. Tell the user in a line what changed.'

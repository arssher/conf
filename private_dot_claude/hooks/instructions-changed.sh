#!/bin/sh
#
# Tells a running session when its instruction files or skills have changed
# on disk since it loaded them. Claude Code reads CLAUDE.md, its rules and
# AGENTS.md at launch and not again, and an invoked skill's text stays as it
# was at the invocation, so an edit -- an apply of a new duet, say -- would
# otherwise reach only new sessions.
#
# One script, two hooks, by its argument:
#   start   SessionStart: takes the session's snapshot, a checksum of each
#           watched file. Every source -- a new session, a resume, /clear, a
#           compaction -- loads the instruction files afresh.
#   prompt  UserPromptSubmit: compares the files with the snapshot. If any
#           differ, it prints a note, which Claude Code adds to the session's
#           context, and takes a new snapshot, so each change is told once.
#           A session without a snapshot -- one that began before this hook,
#           or before snapshots -- gets one, and no note.
#
# On a prompt only, not on tool calls: each check is a process start, about
# 25 ms, and a session working on its own catches up at the next prompt.
# Checksums are taken only once some file is newer than the snapshot; then
# contents decide, so a sync that rewrites files unchanged, bumping their
# mtimes, is not news.
#
# The files are those of the reread skill (skills/reread): managed, user and
# user rules, and the project's, from its directory up to /; and the skills,
# the user's and each such directory's .claude/skills. A skill note lists any
# changed skill: the session knows which it has invoked, the hook does not.
# Unwatched: a nested CLAUDE.md loaded later, an @import, an added directory's
# files, plugins' skills; and a skill changed before a resume or a
# compaction, which keep its old text. Snapshots live in $TMPDIR, by session
# id; a reboot clears them.

export LC_ALL=C
mode=$1
id=$(sed -n 's/.*"session_id" *: *"\([^"]*\)".*/\1/p' | head -n 1)
[ -n "$id" ] || exit 0
dir=${TMPDIR:-/tmp}/claude-instructions
snap=$dir/$id
mkdir -p "$dir" || exit 0

conf=${CLAUDE_CONFIG_DIR:-$HOME/.claude}
d=${CLAUDE_PROJECT_DIR:-$PWD}
set -- "/Library/Application Support/ClaudeCode/CLAUDE.md" \
    /etc/claude-code/CLAUDE.md "$conf/CLAUDE.md" "$conf/rules" \
    "$conf/skills" "$d/.claude/rules"
while :; do
    set -- "$@" "$d/CLAUDE.md" "$d/CLAUDE.local.md" "$d/.claude/CLAUDE.md" \
        "$d/AGENTS.md" "$d/.claude/skills"
    [ "$d" = / ] && break
    d=${d%/*}
    [ -n "$d" ] || d=/
done

# "<crc> <size> <path>" per file. sort -u: walking up from a project under
# $HOME names $HOME/.claude/CLAUDE.md and the user's skills again, as the
# project's there.
snapshot() {
    find -L "$@" -type f -name '*.md' -exec cksum {} + 2>/dev/null | sort -u \
        > "$snap.tmp" && mv "$snap.tmp" "$snap"
}

if [ "$mode" = start ] || [ ! -s "$snap" ]; then
    snapshot "$@"
    exit 0
fi

newer=$(find -L "$@" -type f -name '*.md' -newer "$snap" 2>/dev/null | head -n 1)
[ -n "$newer" ] || exit 0
cp "$snap" "$snap.old" || exit 0
snapshot "$@"
changed=$(comm -13 "$snap.old" "$snap" | sed 's/^[0-9]* [0-9]* //')
rm -f "$snap.old"
[ -n "$changed" ] || exit 0

skills=$(printf '%s\n' "$changed" | grep -F -e "$conf/skills/" -e /.claude/skills/)
instructions=$(printf '%s\n' "$changed" | grep -vF -e "$conf/skills/" -e /.claude/skills/)
if [ -n "$instructions" ]; then
    printf '%s\n%s\n%s\n' \
        'Instruction files changed on disk since this session loaded them:' \
        "$instructions" \
        'Re-read them fresh from disk and follow their current text: where it differs from your copy, it replaces it. Tell the user in a line what changed.'
fi
if [ -n "$skills" ]; then
    printf '%s\n%s\n%s\n' \
        'Skill files changed on disk since this session started, or since the last such note:' \
        "$skills" \
        'Re-read those of the skills this session has invoked, fresh from disk, and follow their current text: where it differs from your copy, it replaces it. The others need nothing. If you re-read any, tell the user in a line what changed.'
fi

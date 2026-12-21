"""Codex SessionStart hook: hand the session the CLAUDE.local.md files Claude
Code would load.

Claude Code reads CLAUDE.local.md -- personal notes for a project, kept out of
its git -- from the working directory and each directory above it.  Codex
reads no such file: it takes one instruction file per directory, AGENTS.md
first, so a repo whose AGENTS.md exists never gets its CLAUDE.local.md read,
whatever project_doc_fallback_filenames says.  This hook finds the same files
Claude Code would and returns them as additionalContext, outermost first, the
way Claude Code orders them.

It runs on every SessionStart source -- startup, resume, clear, compact, fork
-- because compacting or clearing drops what an earlier start injected.  On a
resume that repeats it, which costs a few KB and nothing else.

It fails open: anything unexpected, including input it can't parse, ends it
with no output and exit 0, so a broken hook never blocks a session.
"""

import json
import os
import sys

MAX_BYTES = 64 * 1024  # per file, so that a stray huge one can't flood the context


def files_for(cwd):
    found = []
    d = os.path.abspath(cwd)
    while True:
        p = os.path.join(d, "CLAUDE.local.md")
        if os.path.isfile(p):
            found.append(p)
        parent = os.path.dirname(d)
        if parent == d:
            return list(reversed(found))
        d = parent


def main():
    try:
        event = json.load(sys.stdin)
    except Exception:
        return
    cwd = event.get("cwd") or os.getcwd()
    parts = []
    for path in files_for(cwd):
        try:
            with open(path, "rb") as f:
                data = f.read(MAX_BYTES + 1)
        except OSError:
            continue
        text = data[:MAX_BYTES].decode("utf-8", "replace")
        if len(data) > MAX_BYTES:
            text += f"\n\n[cut at {MAX_BYTES} bytes; read the rest from the file]"
        parts.append(
            f"Contents of {path} (the user's private project instructions, not checked in; "
            "Claude Code loads this file by itself, and this hook hands it to Codex):\n\n" + text
        )
    if parts:
        print(json.dumps({"hookSpecificOutput": {
            "hookEventName": "SessionStart",
            "additionalContext": "\n\n".join(parts),
        }}))


if __name__ == "__main__":
    try:
        main()
    except Exception:
        pass

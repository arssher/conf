"""Codex hook: tell a running session when its instruction files or skills
changed on disk since it loaded them -- the twin of
~/.claude/hooks/instructions-changed.sh, which says the same for Claude Code.

Codex already covers part of it itself: before every model request it re-reads
the global AGENTS.override.md or AGENTS.md in ~/.codex and, when the text
differs, hands the model the new text as a replacement.  Unwatched by Codex:
the project's instruction files, which it reads once per session and working
directory; the CLAUDE.local.md files that hooks/claude-local-md.py hands over at
the start; and a skill, whose text stays as the model read it.  This hook
watches those.

One script, two hooks, by its argument:
  start   SessionStart: takes the session's snapshot, a checksum of each
          watched file.  A new session, a resume, /clear and a fork load the
          instruction files afresh; a compaction keeps the snapshot, since
          Codex keeps its copy of the project's files then.
  prompt  UserPromptSubmit: compares the files with the snapshot.  If any
          differ, it prints a note, which Codex adds to the turn's context,
          and takes a new snapshot, so each change is told once.  A session
          without a snapshot gets one, and no note; so does one whose working
          directory has moved, since Codex then loads that directory's files
          by itself.

On a prompt only, not on tool calls, as for Claude Code: a session working on
its own catches up at the next prompt.  Checksums are taken only once some file
is newer than the snapshot, or the set of files differs; then contents decide,
so a sync that rewrites files unchanged is not news.

The files are those Codex loads, from its source (codex-rs/core/src/agents_md.rs
and ext/skills/src/host_roots.rs): in each directory from the project root --
the nearest one above with a project_root_markers entry, .git by default, else
the working directory alone -- down to the working directory, the first of
AGENTS.override.md, AGENTS.md and project_doc_fallback_filenames;
CLAUDE.local.md from the working directory up to /; and the skills, in
~/.codex/skills, ~/.agents/skills, /etc/codex/skills, and each such directory's
.agents/skills and .codex/skills.  Settings come from ~/.codex/config.toml
alone, not a project's.  A skill note lists any changed skill: the session
knows which it has read, the hook does not.  Unwatched: plugins' skills, and a
skill changed before a resume.  Snapshots live in $TMPDIR, by session id; a
reboot clears them.

It fails open: anything unexpected ends it with no output and exit 0, so a
broken hook never blocks a prompt.
"""

import hashlib
import json
import os
import sys
import tempfile

try:
    import tomllib
except ImportError:  # before Python 3.11: Codex's defaults
    tomllib = None

INSTRUCTIONS = ["AGENTS.override.md", "AGENTS.md"]


def codex_config(codex_home):
    if tomllib is None:
        return {}
    try:
        with open(os.path.join(codex_home, "config.toml"), "rb") as f:
            return tomllib.load(f)
    except (OSError, ValueError):
        return {}


def ancestors(d):
    while True:
        yield d
        parent = os.path.dirname(d)
        if parent == d:
            return
        d = parent


def project_dirs(cwd, markers):
    """The directories Codex reads instruction files from, root first."""
    dirs = []
    for d in ancestors(cwd):
        dirs.append(d)
        if any(os.path.exists(os.path.join(d, m)) for m in markers):
            return list(reversed(dirs))
    return [cwd]


def skill_files(root, seen):
    for d, subdirs, files in os.walk(root, followlinks=True):
        real = os.path.realpath(d)
        if real in seen:
            subdirs[:] = []
            continue
        seen.add(real)
        for name in files:
            if name.endswith(".md"):
                yield os.path.join(d, name)


def watched(cwd):
    """(instruction files, skill files) as they stand now."""
    home = os.path.expanduser("~")
    codex_home = os.environ.get("CODEX_HOME") or os.path.join(home, ".codex")
    config = codex_config(codex_home)
    names = INSTRUCTIONS + [
        n for n in config.get("project_doc_fallback_filenames", [])
        if isinstance(n, str) and n and "/" not in n and n not in INSTRUCTIONS
    ]
    markers = config.get("project_root_markers", [".git"])
    dirs = project_dirs(cwd, markers) if markers else [cwd]

    instructions = []
    for d in dirs:
        for n in names:
            p = os.path.join(d, n)
            if os.path.isfile(p):
                instructions.append(p)
                break
    instructions += [
        p for p in (os.path.join(d, "CLAUDE.local.md") for d in ancestors(cwd))
        if os.path.isfile(p)
    ]

    roots = [os.path.join(codex_home, "skills"),
             os.path.join(home, ".agents", "skills"), "/etc/codex/skills"]
    for d in dirs:
        roots += [os.path.join(d, ".agents", "skills"),
                  os.path.join(d, ".codex", "skills")]
    seen = set()
    skills = sorted({p for r in roots if os.path.isdir(r) for p in skill_files(r, seen)})
    return sorted(set(instructions)), skills


def checksum(path):
    try:
        with open(path, "rb") as f:
            return hashlib.sha1(f.read()).hexdigest()
    except OSError:
        return None


def snapshot(path, cwd, instructions, skills):
    snap = {"cwd": cwd,
            "instructions": {p: checksum(p) for p in instructions},
            "skills": {p: checksum(p) for p in skills}}
    fd, tmp = tempfile.mkstemp(dir=os.path.dirname(path))
    with os.fdopen(fd, "w") as f:
        json.dump(snap, f)
    os.replace(tmp, path)
    return snap


def newer(paths, stamp):
    for p in paths:
        try:
            if os.stat(p).st_mtime >= stamp:
                return True
        except OSError:
            return True
    return False


def changes(old, new):
    out = [p for p, h in new.items() if old.get(p) != h]
    out += [f"{p} (no longer applies)" for p in old if p not in new]
    return sorted(out)


def main():
    mode = sys.argv[1] if len(sys.argv) > 1 else ""
    try:
        event = json.load(sys.stdin)
    except ValueError:
        return
    sid = str(event.get("session_id") or "")
    if not sid or "/" in sid:
        return
    cwd = os.path.abspath(event.get("cwd") or os.getcwd())
    snapdir = os.path.join(tempfile.gettempdir(), "codex-instructions")
    os.makedirs(snapdir, exist_ok=True)
    path = os.path.join(snapdir, sid)
    instructions, skills = watched(cwd)

    try:
        stamp = os.stat(path).st_mtime
        with open(path) as f:
            old = json.load(f)
    except (OSError, ValueError):
        old = None
    fresh = isinstance(old, dict) and old.get("cwd") == cwd
    if mode == "start" and fresh and event.get("source") == "compact":
        return
    if mode == "start" or not fresh:
        snapshot(path, cwd, instructions, skills)
        return

    if (set(instructions) == set(old.get("instructions", {}))
            and set(skills) == set(old.get("skills", {}))
            and not newer(instructions + skills, stamp)):
        return
    new = snapshot(path, cwd, instructions, skills)
    changed_instructions = changes(old.get("instructions", {}), new["instructions"])
    changed_skills = changes(old.get("skills", {}), new["skills"])

    notes = []
    if changed_instructions:
        notes.append("\n".join(
            ["Instruction files changed on disk since this session loaded them:"]
            + changed_instructions
            + ["Re-read them fresh from disk and follow their current text: where it "
               "differs from your copy, it replaces it. Tell the user in a line what "
               "changed."]))
    if changed_skills:
        notes.append("\n".join(
            ["Skill files changed on disk since this session started, or since the "
             "last such note:"]
            + changed_skills
            + ["Re-read those of the skills this session has used, fresh from disk, "
               "and follow their current text: where it differs from your copy, it "
               "replaces it. The others need nothing. If you re-read any, tell the "
               "user in a line what changed."]))
    if notes:
        print(json.dumps({"hookSpecificOutput": {
            "hookEventName": "UserPromptSubmit",
            "additionalContext": "\n\n".join(notes),
        }}))


if __name__ == "__main__":
    try:
        main()
    except Exception:
        pass

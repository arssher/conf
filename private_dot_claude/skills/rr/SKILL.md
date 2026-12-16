---
# The directory, rr, is the short name and `name` the long one: Claude Code
# takes both, /rr and /reread. Not /rc, which is Remote Control's.
name: reread
description: Re-read the instruction files and skills this session loaded, which may have changed since, and follow their current text. Started by hand, /reread or /rr.
disable-model-invocation: true
---

# Re-read

The instructions and skills this session loaded may have changed on disk
since. Read them again, fresh from disk, and follow what they say now:
where a fresh copy differs from the one in context, it replaces it.

- Instruction files, as Claude Code loads them at launch:
  - managed: `/Library/Application Support/ClaudeCode/CLAUDE.md` on macOS,
    `/etc/claude-code/CLAUDE.md` on Linux;
  - user: `~/.claude/CLAUDE.md` and `~/.claude/rules/**/*.md`, under
    `$CLAUDE_CONFIG_DIR` instead if it is set;
  - project: `CLAUDE.md`, `.claude/CLAUDE.md`, `CLAUDE.local.md` and
    `AGENTS.md` in the working directory and each directory above it, and
    the project's `.claude/rules/**/*.md`;
  - those loaded since launch: nested `CLAUDE.md` files in subdirectories,
    and the instruction files of directories added to the session;
  - the auto-memory index, `MEMORY.md`;
  - every file the above import with `@path`.
- Skills: the `SKILL.md` of each skill invoked in this session, whose text
  in context is the one from its invocation, never refreshed. The list of
  available skills needs nothing: Claude Code keeps it current by itself,
  and if a skill is missing there, tell me to run `/reload-skills`, which
  only I can run.
- Skip files that don't exist. Then tell me in a line or a short list what
  changed, or that nothing did.

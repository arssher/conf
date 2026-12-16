---
# The directory, rr, is the short name and `name` the long one: Claude Code
# takes both, /rr and /reread. Not /rc, which is Remote Control's. Codex goes
# by `name` alone, $reread, and reads agents/openai.yaml beside this file.
name: reread
description: Re-read the instruction files and skills this session loaded, which may have changed since, and follow their current text. Started by hand -- /reread or /rr in Claude Code, $reread in Codex.
disable-model-invocation: true
---

# Re-read

The instructions and skills this session loaded may have changed on disk
since. Read them again, fresh from disk, and follow what they say now:
where a fresh copy differs from the one in context, it replaces it.

- Instruction files, as your agent loads them at launch. In Claude Code:
  - managed: `/Library/Application Support/ClaudeCode/CLAUDE.md` on macOS,
    `/etc/claude-code/CLAUDE.md` on Linux;
  - user: `~/.claude/CLAUDE.md` and `~/.claude/rules/**/*.md`, under
    `$CLAUDE_CONFIG_DIR` instead if it is set;
  - project: `CLAUDE.md`, `.claude/CLAUDE.md`, `CLAUDE.local.md` and
    `AGENTS.md` in the working directory and each directory above it, and
    the project's `.claude/rules/**/*.md`;
  - those loaded since launch: nested `CLAUDE.md` files in subdirectories,
    and the instruction files of directories added to the session;
  - the auto-memory index, `MEMORY.md`.

  In Codex:
  - `AGENTS.override.md`, or else `AGENTS.md`, in `~/.codex`, or in
    `$CODEX_HOME` if it is set;
  - from the project root, typically the git root, down to the working
    directory: in each directory the first of `AGENTS.override.md`,
    `AGENTS.md` and the names in `project_doc_fallback_filenames`.

  In both, every file the above import (`@path`, in Claude Code) or tell you
  to read as part of them.
- Skills: the `SKILL.md` of each skill invoked in this session, whose text
  in context is the one from its invocation, never refreshed. The list of
  available skills needs nothing: your agent keeps it current by itself.
  If a skill is missing there, tell me: in Claude Code I run
  `/reload-skills`, in Codex I restart it.
- Skip files that don't exist. Then tell me in a line or a short list what
  changed, or that nothing did.

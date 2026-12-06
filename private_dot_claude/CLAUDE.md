# Working with me

## Editing files

Change files whichever way is more efficient: the Edit and Write tools, whose
edits arrive as reviewable diffs, or a script in Bash where that is simpler —
mechanical changes, or edits the tools express awkwardly. Bash also remains
the tool for reading and searching, `git`, and verification.

## Web pages

When reading a web page directly fails for any reason (a WebFetch error,
HTTP 403 or 429, a bot check, a page that only renders with JavaScript), open
it in Chrome with the claude-in-chrome tools, if available, instead of giving
up or settling for search snippets.

## About me

The personal half of this lives in `~/.claude/rules/about-me.md`. Absent is
fine; don't recreate it -- that path wants a symlink into the private stash.

## This file and its twin

Codex reads the same guidance from `~/.codex/AGENTS.md`, which is a separate
copy rather than a link, because the tool names differ between the two. Change
one and consider whether the other wants the same change. Both are applied
from the dotfiles repo, this one from `private_dot_claude/CLAUDE.md`.

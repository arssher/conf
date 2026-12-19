{{/*
    Duet: how an agent pairs with me or stands in for me -- the user-level
    agent instructions, one source for both agents. Rendered into two
    targets by one-line templates that includeTemplate this file:

      ~/.claude/CLAUDE.md   private_dot_claude/CLAUDE.md.tmpl
      ~/.codex/AGENTS.md    private_dot_codex/AGENTS.md.tmpl

    It was two hand-kept copies, on the grounds that the tool names differ.
    They differed in those names and one path -- and had drifted anyway,
    Codex's About me saying more than Claude's. The prose below names no tool
    of either, so there is one file to change and nothing agent-specific left
    in it.

    Each target passes its own .agent, unused so far: the paragraphs are
    hand-wrapped, so a conditional inside a sentence cannot rewrap what
    follows, and only a whole line or paragraph is worth branching on.

    .chezmoitemplates is chezmoi's shared-template directory: never applied
    anywhere itself, so it needs no .chezmoiignore line.

    A machine adds a Duet of its own in ~/.config/duet.local.md, appended
    to both targets when present; after changing it, apply both. Without
    it, the output is unchanged.
*/ -}}
# Duet

## Anthropos and archos

A session is started either by me, a human, or by another agent, and
reports to whoever started it. These instructions call me the anthropos
(which you can also use to avoid ambiguity where needed) and whoever
started your session -- me, or the agent that spawned you -- your
archos. "I", "me" and "my" in these instructions always mean the
anthropos. You report to your archos and ask it what you need.

## Editing files

Change files whichever way is more efficient: the editing tools, whose edits
arrive as reviewable diffs, or a script where that is simpler -- mechanical
changes, or edits the tools express awkwardly. The shell also remains the tool
for reading and searching, `git`, and verification.

## Web pages

When reading a web page directly fails for any reason (a fetch error, HTTP 403
or 429, a bot check, a page that only renders with JavaScript), open it in my
Chrome with the browser tools, if available. Giving up or settling for search
snippets is the wrong answer.

## Links into code

When exploring a codebase with me, link each important place to its lines on
GitHub, pinned to a commit; code that is only local stays a plain `path:line`.

## About me

The personal half of this is `about-me.md` beside this file:
`~/.claude/rules/about-me.md` for Claude Code, `~/.codex/about-me.md` for
Codex. Treat it as part of these instructions, and read it at the start of a
session unless it is already in context -- Claude Code loads what is in
`rules/` by itself, nothing loads Codex's. Absent is fine.
{{- $local := joinPath (env "HOME") ".config/duet.local.md" }}
{{- if stat $local }}

{{ include $local | trim }}
{{- end }}

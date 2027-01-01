# A chezmoi source directory

Config files for $HOME, kept in [chezmoi](https://www.chezmoi.io).  Nothing
here is the live config: `chezmoi apply` copies it into place, and a file's
name in the source is not its name in $HOME.

**[readme.txt](readme.txt) is the documentation.**  Read it before changing
anything structural, and keep it current when you do.  It has the workflow, the
source naming rules, what `chezmoi init` does, the things that are easy to get
wrong, where the content that is *not* in this repo lives, and the notes on
bringing up a fresh machine.  It stays readme.txt -- do not rename it, and do
not fold it into this file.

## Working here

- Editing a file here changes nothing until `chezmoi apply`.  Show `chezmoi
  diff` first, so the change is reviewable, then run the apply yourself -- a
  change cannot be tested until it is applied.  Committing and pushing still
  wait to be asked for.
- When the user has edited the live file instead, `chezmoi re-add` brings it
  back into the source.  Don't copy it over by hand.  Not for the merged
  files, `~/.claude/settings.json` and `~/.codex/config.toml`: their managed
  keys are data in `.chezmoidata/`, and everything else in them stays local.
  Nor for Kimi's `config.toml` and `tui.toml`, merged the same way but with
  their keys in the templates -- and config.toml holds Kimi's tokens.
  Nor for Cursor's two on mac, which are rendered from vscode's: edit those
  instead -- vscode/readme.txt has where.  Nor for karabiner.json, made from
  karabiner.base.json: edit that.
- Source names carry attributes: `dot_` for a leading dot, `private_` for 0700,
  `executable_` for +x, a `.tmpl` suffix for templating.  Nested paths need the
  prefix at every level, and a missing one makes chezmoi treat the file as
  internal and silently never apply it.
- `.chezmoiignore` patterns are TARGET paths -- where a file would land under
  $HOME, not where it sits here.  The file is itself always a template.
- chezmoi reads the filesystem, not git.  Anything in the source dir gets
  applied unless `.chezmoiignore` says otherwise, so repo-only content -- docs,
  tools, this file -- needs a line there.  Gitignored is not chezmoi-ignored.
- The repo is public (`github.com/arssher/conf`).  No secrets and no machine
  state; that lives outside the repo, under `$CONFPATH`.
- Commit subjects name the thing touched, then say what changed in lowercase:
  `.profile: guard the .cargo/env sourcing`.  Commit in the source dir as
  usual, only when asked.
- Keep what you add to notes and rules -- the agent instructions applied
  from here, readme.txt, a skill -- concise; reasoning is welcome, as long as
  it is concise too.  Describe what a thing holds and when it helps rather
  than command; save commands for what must hold.
- A skill's `description` is a short what-and-when, a sentence or two.
  Claude Code and Codex list every skill's description in every session;
  the body, which has the rest, loads only when the skill runs.

Per-directory notes live beside the thing they describe:
[dot_emacs.d/kbd-diagram/AGENTS.md](dot_emacs.d/kbd-diagram/AGENTS.md),
[private_dot_config/private_karabiner/AGENTS.md](private_dot_config/private_karabiner/AGENTS.md).

Notes on vscode's config. Nothing in this directory is applied: the files
themselves live where chezmoi applies them from.

  keybindings.json, one per platform:
    linux  ~/.config/Code/User/keybindings.json
           <- private_dot_config/Code/User/keybindings.json
    macos  ~/Library/Application Support/Code/User/keybindings.json
           <- "private_Library/private_Application Support/private_Code/User/"

  settings.json, both platforms from one source:
    .chezmoitemplates/vscode-settings.json       the content
    linux  ~/.config/Code/User/settings.json
           <- private_dot_config/Code/User/settings.json.tmpl
    macos  ~/Library/Application Support/Code/User/settings.json
           <- "private_Library/.../private_Code/User/settings.json.tmpl"

  Cursor, vscode underneath, gets both on mac, from the same sources:
    keybindings.json  ~/Library/Application Support/Cursor/User/
                      <- "private_Library/.../private_Cursor/User/
                         keybindings.json.tmpl", which renders the mac
                         vscode file verbatim
    settings.json     merged, not owned, by modify_settings.json beside it

Each keybindings file is .chezmoiignore'd on the other platform. The mac file
is the shorter of the two: karabiner turns the gestures into standard macOS
keys before vscode sees them, so the per-widget bindings the linux file needs
-- one alt+i for the suggest widget, one for lists, one for notebooks -- are
covered there by a real arrow key. Its header lists what karabiner delivers, so
what is missing from it is missing on purpose.

settings.json used to sit in this directory as a backup that nothing applied,
and fell behind the live file. It was moved to the linux path with the live
linux content as its starting point, and now feeds both platforms.

Unlike the keybindings, it is one source: the content lives in
.chezmoitemplates/vscode-settings.json and each platform's target is a one-line
template that includeTemplates it. chezmoi never applies .chezmoitemplates
itself, so it needs no .chezmoiignore line. Two keys differ and are behind an
os check in there:

  terminal.integrated.defaultProfile.linux   linux only. vscode's own key is
                                             platform-suffixed, so it would be
                                             inert on mac rather than wrong,
                                             but carrying it would just invite
                                             someone to "fix" it.
  python.defaultInterpreterPath              /bin/python3 on linux, which does
                                             not exist on macOS at all --
                                             Apple's is /usr/bin/python3 and
                                             .sh_env puts homebrew ahead of it,
                                             so mac gets
                                             /opt/homebrew/bin/python3.

Checked when it was wired up: the linux render is key-for-key the file it
replaced, and the two renders differ in exactly those two keys and nothing
else. Worth re-checking the same way after editing the template --
`chezmoi cat ~/.config/Code/User/settings.json` renders one without applying
it, and the os can be forced with
`chezmoi execute-template '{{ includeTemplate "vscode-settings.json" (dict "chezmoi" (dict "os" "linux")) }}'`.

The mac had no live settings.json at all when this was done, so nothing of its
own was overwritten. A machine that does have one wants comparing first.

One template trap: use {{- if }} and {{- end }}, which trim to the left. The
right-trimming {{ if -}} form eats the indentation of the line that follows the
block, and the result is valid JSON that looks mangled.


Cursor, mac only for now.

Cursor is vscode underneath: the same command ids, the same settings keys, the
same keybindings.json schema. So it takes vscode's config rather than a copy
of its own that would drift.

keybindings.json is a one-line template that includes the mac vscode file as
it is. Edit the vscode one: re-add works there, and not on a template. Karabiner
lists Cursor's bundle id beside vscode's in the two rules scoped to vscode, so
the left cmd gestures this file expects reach Cursor too.

settings.json is merged rather than owned, the way ~/.claude/settings.json is.
Keys that Cursor, its extensions or anything else on the machine put there
stay; each top-level key of .chezmoitemplates/vscode-settings.json is set over
them; update.mode is set apart, vscode's switching its updater off and Cursor's
silentlyApplyOnQuit, which installs updates without asking. A file
whose managed keys already match is left byte for byte, comments included; a
drifted one is rewritten as plain sorted JSON, and its comments are lost. The
template's header has the rest.
  chezmoi diff "$HOME/Library/Application Support/Cursor/User/settings.json"

So a setting changed in Cursor's UI stays machine-local, and one changed to a
managed key is put back by the next apply. To change one for good, change it in
the shared settings, which changes vscode's too.

Installing extensions is Cursor's alone: .chezmoidata/cursor.toml lists them,
and .chezmoiscripts/run_onchange_after_70-cursor-extensions.sh installs the
ones missing whenever the list changes. It only adds. vscode's come from
Settings Sync instead, below, and its own .chezmoidata/vscode.toml is a record
that nothing applies. The list's header says what to prefer and why; the
script's, how it installs when the CLI cannot do it by id.


Settings Sync stays ON, with Settings and Keyboard Shortcuts taken out of it.

Those two files are chezmoi's now: sync writes keybindings.json and
settings.json and so does chezmoi, and with both on each file is whichever
wrote last. settingsSync.keybindingsPerPlatform (default true) keeps the
platforms' keybindings apart but does not stop sync owning the file. The rest
-- snippets, tasks, ui state, profiles, prompts -- has no home here and keeps
travelling by sync. Extensions do have one now: .chezmoidata/vscode.toml lists
them, as a record and a way to seed a machine that has none. Sync is still
what keeps the machines in step; nothing applies that file, unlike Cursor's
above.

What sync covers is per machine and the dotfiles cannot carry it: it is
machine state in globalStorage, not a settings.json key, and there is no
command-line form of it either. So on every machine where sync is on, once:

  palette > "Settings Sync: Configure..." > untick Settings and Keyboard
  Shortcuts

The ticks are what IS synced -- untick to exclude, not the other way round.

Not `code --sync off`. It is no way to turn sync off for good: it overrides
sync for the vscode it launches and stores nothing -- that session logs
"[AutoSync] Disabled." while sync.enable stays true in state.vscdb, and the
next ordinary launch syncs again. Handed to an already running vscode it does
not even that, only opening a window there. Both seen on linux.

To check a machine, in globalStorage/state.vscdb:

  select key, value from ItemTable where key like 'sync.enable%'

sync.enable.settings and sync.enable.keybindings should both be 'false'. A
resource with no row there is synced: absent means the default, which is on.
A machine with sync.enable absent or false does not sync at all, which is
equally safe. userDataSync.log, in the newest session directory under
~/.config/Code/logs (mac: ~/Library/Application Support/Code/logs), shows which
resources each sync touched.

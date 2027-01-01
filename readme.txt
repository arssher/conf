This repo is a chezmoi source directory. chezmoi keeps $HOME in sync with it.

Workflow:

  chezmoi init --ssh --apply arssher/conf   on a new machine
  chezmoi cd                                shell in the source dir
  chezmoi diff                              what would change in $HOME
  chezmoi apply                             source -> $HOME
  chezmoi re-add                            $HOME -> source
  chezmoi add ~/.newrc                      start managing a new file
  chezmoi update                            git pull, then apply

After chezmoi add, commit in the source dir as usual: chezmoi cd && git add
... && git commit && git push.

What init does, in order:

  1. clones the repo into the source dir, ~/.local/share/chezmoi. If no repo
     is named it initialises an empty git repo there instead. If the source
     dir is already a git repo it leaves it alone.
  2. renders .chezmoi.toml.tmpl into ~/.config/chezmoi/chezmoi.toml.
  3. runs chezmoi apply -- but only if --apply was given.

So plain `init` touches nothing in $HOME: init, then diff, then apply is the
cautious order, and the diff is worth reading the first time.

--ssh makes it guess git@github.com:... rather than an https URL, which is
what you want if you also push from the machine.


Source naming:

  dot_foo              -> ~/.foo
  executable_foo       -> +x on the target. Required: git records only one
                          exec bit and chezmoi does not infer the mode from it.
  private_dot_config   -> ~/.config at 0700. private_ strips group and world
                          bits whatever the umask. It applies to that entry
                          only, not recursively.

  Nested dotfiles need the prefix at every level, e.g.
  dot_gdb/vuvova-gdb-tools/dot_gitignore. Miss it and chezmoi treats the file
  as internal and silently never applies it.


Things that are easy to get wrong:

  .chezmoiignore matches TARGET paths, not source paths. The script archive is
  ".bash_scripts/archive", not "dot_bash_scripts/archive". Spelled the source
  way it matches nothing and the archive gets applied.

  A .tmpl suffix is load-bearing. Without it {{ include ... }} and
  {{ .chezmoi.destDir }} are not evaluated and the file quietly behaves as a
  literal string.

  chezmoi reads the filesystem, not git. Gitignored is not chezmoi-ignored, so
  anything sitting in the source dir gets applied unless .chezmoiignore says
  otherwise.

  File modes come from the umask, which is pinned in .chezmoi.toml.tmpl so that
  every machine produces the same 0755/0644 regardless of its own umask.

  chezmoi apply does NOT delete files it does not manage. Removing something
  from the source leaves the copy in $HOME alone.

  dot_bash_scripts/archive/ is tracked but .chezmoiignore'd: scripts parked for
  review, never applied. To put one back on PATH:
    chezmoi cd
    git mv dot_bash_scripts/archive/foo.sh dot_bash_scripts/bin/executable_foo.sh
  A few of them lack +x, so chmod when promoting.

  docs/, bootstrap/, vscode/ and fonts/ are likewise tracked but not applied.
  vscode/ holds only notes now: its keybindings and settings.json are applied
  per platform, see Shortcuts below. fonts/ holds a build that a script runs,
  see Ubuntu Mono derivative Math below.


Shell startup files:

  Two shells, one environment. ~/.sh_env holds everything both need -- PATH,
  CONFPATH, locale, EDITOR, the core limit, nvm/cargo/deno -- and three files
  source it so that no shell misses it:

    ~/.zshenv    every zsh: login or not, interactive or not, scripts too
    ~/.bashrc    every bash, from the top, above the interactivity guard
    ~/.profile   a login sh/dash, plus a login bash, which then sources .bashrc

  .sh_env must therefore stay POSIX and silent -- dash reads it, and output
  from it corrupts scp and rsync. It guards itself with an exported
  SH_ENV_LOADED so the environment loads once per session tree, not once per
  nested shell. .profile clears that guard first, since a login can inherit it
  stale from the previous session; .profile has how. Changes to .sh_env reach
  new terminals only after the next login. To re-read it after an edit, run
  source_env: a function defined
  there, so both shells have it, which clears that guard and GLOBAL_VARS_LOADED
  and sources both files.

  The private ~/.global_vars is NOT sourced from .sh_env. It holds API tokens,
  and .sh_env is read by .profile, which the X11 session sources -- see
  .profile's header. It is sourced from the interactive halves of .bashrc and
  .zshrc instead, so a non-interactive shell does not get it.

  ~/.zprofile calls sh_env_homebrew_path, defined in .sh_env's PATH
  section above the guard so nested shells have it too. It restores Homebrew
  priority after macOS's system login setup, without reloading toolchains or
  the private environment. PATH configuration stays in .sh_env. It also calls
  sh_env_claude_path, which in Claude Code's shells, and nowhere else, does the
  same for the sudo wrapper in ~/.bash_scripts/claude-bin; .sh_env's "sudo
  from Claude Code" section has why.

  The interactive halves stay per-shell: .bashrc below its `case $- in *i*)`
  guard, and .zshrc, which holds key bindings and the claude() wrapper
  described below.

  macOS gotcha: /etc/zprofile runs path_helper in every login shell, and it
  builds PATH from /etc/paths, then /etc/paths.d, then inherited entries.
  /etc/paths.d/homebrew therefore puts Homebrew after /usr/bin. .zshenv runs
  before this; .zprofile runs after it and restores Homebrew's bin and sbin
  ahead of system tools. The function removes existing Homebrew entries first
  so repeated calls do not duplicate them. bootstrap_mac.sh includes
  `brew install python`; with this ordering, its python3 wins over Apple's.

  Installers write into these files: rustup appends to ~/.profile always and
  to ~/.zshenv whenever zsh is on PATH, and the claude installer has written
  ~/.zshrc before. Both are managed here, so such an append shows up as
  `chezmoi diff` drift and is reverted by the next apply -- hence
  --no-modify-path on the rustup line in bootstrap_mac.sh.


Shortcuts:

  Ergoemacs-inspired text manipulation shortcuts are supposed to be
  mostly kept in sync in the following places:
  - emacs
  - readline's ~/.inputrc
  - vscode, one keybindings.json per platform:
      linux  private_dot_config/Code/User/
      macos  "Library/Application Support/Code/User/"
    Each is .chezmoiignore'd on the other platform. settings.json is applied
    beside each, both from one shared template; vscode/readme.txt has the
    notes. The mac file is the shorter by far, because karabiner turns
    the gestures into standard macOS keys before vscode sees them: a real arrow
    serves the suggest widget, lists and notebooks at once. xremap does the
    same on linux; the linux file's alt+i binding for each widget is only a
    fallback for when it is not running. The mac file's header lists what
    karabiner covers, so what is missing from it is missing on purpose.
    Settings Sync must leave settings and keybindings out, or it and chezmoi
    overwrite each other. Cursor, on
    mac, gets the mac keybindings and the shared settings too, the settings
    merged into its own file rather than owning it.
  - ~/.zshrc
  - libedit's ~/.editrc
  - linux outside emacs through xremap, see below
  - macos whenever possible through karabiner remaps:

  The rules are private_dot_config/private_karabiner/karabiner.base.json:
  edit that. private_karabiner.json.tmpl beside it makes the live
  karabiner.json, the base unchanged unless the machine has a
  ~/.config/karabiner/karabiner.local.json, which can make one app behave like
  another -- a second terminal like ghostty, say -- and add rules of its own
  ahead of the base's. The template's header documents the format. Being a
  template, it takes no `chezmoi re-add`: carry a live edit into the base by
  hand.

  private_dot_config/private_karabiner/karabiner.edn is the same rules in
  goku's EDN form. Kept for clarity: json has nowhere to put a comment, so
  the rationale sits inside the "description" fields karabiner shows in its
  UI, and each bundle id is repeated in every manipulator that needs it.
  NOT migrated -- nothing generates the json from it and .chezmoiignore keeps
  it out of $HOME, so it has to be updated by hand whenever the json changes
  or it goes stale and misleads. Its own header covers the goku syntax.

  xremap is karabiner's counterpart on linux, left alt in place of left cmd.
  Both send real keys -- arrows, Home, End, ctrl+arrows, BackSpace, Delete --
  rather than ESC+letter, so full-screen terminal programs such as Claude Code
  understand the gestures, not only readline. That is also why .inputrc and
  .zshrc bind the bare arrows to the same history search as M-i/M-k.

  It runs in two halves. A system service, as its own `xremap` user in the
  input group, holds the keyboards; a user unit, xremap-bridge, tells it over
  a socket which window has focus, so that emacs can be left alone. Nothing
  you run gets the input group. The daemon reads root-owned copies in /etc,
  never the ones chezmoi applies, so an edit to private_dot_config/xremap/
  takes two steps:
    chezmoi apply          prints "/etc is behind" -- it never runs sudo
    install_xremap.sh      copies into /etc under sudo, restarts the daemon
  The unit's header has the reasoning; install_xremap.sh pins the version.

  Where a binding goes: karabiner (xremap on linux), or the app.

  karabiner takes what is common: the ergoemacs gestures, and the few
  commands every app has under a key of its own -- tab switching so far.
  Made once there, below the apps, they save work in two ways. Across apps:
  the keys these gestures become -- arrows, Home and End, option+arrow,
  backspace -- mean the same in every app, so one rule serves them all, where
  binding the gestures app by app would take a binding in each. And within an
  app: a real key reaches every part of it at once. vscode moves the cursor on
  separate bindings in its editor, suggest widget, lists and notebooks; a real
  arrow covers them all, where a gesture bound in vscode needs one binding for
  each.

  karabiner also takes anything on the left cmd layer, even for a single app,
  because apps cannot tell left cmd from right: a gesture on left cmd that
  leaves right cmd its usual meaning can only be made below them. Linux needs
  no such step: left alt is the gesture key there, and xremap passes
  alt+letter through for the app to bind.

  Whatever karabiner takes, it maps straight to the app's own default key,
  rather than to a new key the app then has to bind: one layer of
  indirection less, and nothing in the app's config. Left cmd + b becomes
  vscode's cmd+p for quick open. A plain option combination bound in the app
  is the fallback, where the default is taken or one rule serves several
  apps: left cmd + m becomes option+m for tab switching in terminals and
  vscode alike.

  The app takes the rest: its own commands, on option and ctrl combinations
  it sees unambiguously, kept in step with the linux file. Putting one of them
  on left cmd costs that letter's cmd shortcut on the left key only -- right
  cmd keeps it -- so it is worth doing when that shortcut is not needed there.
  Left cmd + b is vscode's quick open that way, and right cmd + b still
  toggles its sidebar.


Window switching on mac, Hammerspoon:

  cmd+` goes to the frontmost app's previous window, most recently used
  first, so pressing it again comes back; cmd+shift+` opens a picker of that
  app's windows in the same order, filtered by title as you type, with the
  previous window on top for Enter. macOS's own cmd+` cycles in a fixed order
  instead and has nothing for "the last one".

  Three pieces, none of which complains when another is missing:
    karabiner    turns the physical cmd+` into cmd+F19, which survives a
                 russian layout; its rule says why
    bootstrap    turns off macOS's "Move focus to next window", symbolic
                 hotkey 27, which would take cmd+F19 first
    Hammerspoon  ~/.hammerspoon/init.lua, from dot_hammerspoon/, binds
                 cmd+F19 and cmd+shift+F19, and starts itself at login

  Hammerspoon needs the Accessibility grant, given by hand once per machine;
  without it, or with it not running, cmd+` does nothing at all. The config
  reloads itself when chezmoi apply rewrites it. init.lua has the choices:
  why recency is tracked by hand, which windows count, what minimized ones
  do. The `hs` command line tool, linked by the cask, runs Lua in the live
  instance -- `hs -c 'hs.reload()'` -- and Hammerspoon's console shows its
  log. Linux has no counterpart; .chezmoiignore keeps the config off it.


Codex config:

  private_dot_codex/modify_private_config.toml manages a few settings inside
  ~/.codex/config.toml through chezmoi's modify-template support; the template
  says which ones and why. Everything else there -- model, plugins, MCP
  servers, project trust -- is read from the live file and retained, rather
  than copied into this public repo. Do not re-add the whole Codex config.
  Auth files and session state stay local.

  Codex writes that file itself, so a setting changed from inside it
  (/statusline, `codex features enable`) stays machine-local until the
  template is taught about it. Teaching it means a dig for the current value
  and a setValueAtPath beside the ones already there -- in that order, for the
  reason the template gives.

  codex.toml has settings, enforced on every apply, a table of more of them
  for one platform, named as chezmoi names the OS (codex.darwin), and ensure
  entries, appended to lists that others add to as well, such as
  hooks.SessionStart, unless an equal entry is already there. That list
  carries hooks/claude-local-md.py, which hands a session the CLAUDE.local.md
  files Claude Code would load and Codex never reads itself; it and
  hooks.UserPromptSubmit carry hooks/instructions-changed.py, which tells a
  running session that its instruction files or skills changed on disk.

  Codex runs none of these until they are trusted: the TUI asks at startup,
  and /hooks shows and trusts them. Trust goes by an entry's place in its
  list as well as its text, so an edit, or another tool moving its own
  entries, asks again.

  A machine can add settings and ensure entries of its own in
  ~/.config/chezmoi/codex.local.toml, shaped as codex.toml, which the merge
  reads if it exists; the template's header has the details. After changing
  it, apply as below.

  If the managed settings already match, the file is left byte for byte
  unchanged. Changing one re-serializes TOML, preserving other settings'
  values but normalizing formatting and dropping comments. Apply just this
  target with:
    chezmoi diff ~/.codex/config.toml
    chezmoi apply ~/.codex/config.toml


Claude Code settings:

  ~/.claude/settings.json is merged the same way: the keys this repo cares
  about -- model, effort, theme, the commit trailer, and the SessionStart hook
  in ~/.claude/hooks that keeps the sudo wrapper on PATH -- are data in
  .chezmoidata/claude.toml, reasons beside them, and
  private_dot_claude/modify_private_settings.json merges them into the live
  file. Everything else there is the machine's: plugins enabled on one box and
  not another, permission grants, keys that plugin hooks rewrite. So `chezmoi
  re-add` does not work on this file. To change a managed key for good, change
  it in claude.toml; to start managing one Claude Code wrote, add it there.

  claude.toml has three tables. settings are enforced on every apply.
  ensure entries are appended to lists that others add to as well, such as
  hooks.SessionStart, unless an equal entry is already there.
  defaults are set only while the live file lacks the key, for settings that
  something else may own on a given machine -- the statusline, which another
  tool may install there, wrapped by a plugin that repoints statusLine.command
  at its own script on every prompt.

  A machine can add settings, ensure entries and defaults of its own in
  ~/.config/chezmoi/claude.local.toml, shaped as claude.toml, which the merge
  reads if it exists; the template's header has the details. After changing
  it, apply as below.

  As with Codex, a file whose managed keys already match is left byte for
  byte unchanged; fixing a drifted one rewrites it with sorted keys.
    chezmoi diff ~/.claude/settings.json
    chezmoi apply ~/.claude/settings.json


Kimi Code config:

  Two files under ~/.kimi-code are merged the same way, not owned.
  private_dot_kimi-code/modify_tui.toml sets the status line in tui.toml, which
  executable_statusline.sh beside it renders by reshaping Kimi's payload for
  the Claude Code script; its header has the payload's fields.
  modify_private_config.toml sets default_permission_mode in config.toml, the
  mode a session starts in and the only thing that persists one. Both
  templates say why.

  config.toml also holds the API keys and OAuth pointers login writes, and the
  model catalogue Kimi fetches, so do not re-add it. Kimi writes both files
  itself and reads them at startup, tui.toml also on /reload-tui.
    chezmoi diff ~/.kimi-code/config.toml
    chezmoi apply ~/.kimi-code/config.toml

  mcp.json beside them, mac only, is managed whole: the agents' own browser,
  which .bash_scripts/bin/agent-chrome-mcp starts and explains. AGENTS.md,
  Kimi's user-level instructions, tells it to use that one. The app edits the
  same file, under Settings > Agent & Sessions > Custom instructions; after
  that, `chezmoi re-add` it.


Agent instructions, Duet, one file for both:

  ~/.claude/CLAUDE.md and ~/.codex/AGENTS.md are the same text, rendered from
  .chezmoitemplates/duet.md by a one-line template at each target.
  Edit the shared file; `chezmoi re-add` works on neither path. Its header says
  why one file rather than the two copies that came before. A machine's own
  additions go in ~/.config/duet.local.md, appended to both when present;
  after changing it, `chezmoi apply ~/.claude/CLAUDE.md ~/.codex/AGENTS.md`.


Claude Code and Codex skills:

  Claude Code takes a skill's directory name as well as its `name`, so each
  has two: the directory the long one, easy to find here, and `name` the
  short one to type, which the menu shows. Claude Code has no aliases
  otherwise, and a symlinked second directory loads the skill only once:

  private_dot_claude/skills/noclue is /nc: re-explain the previous message,
  which I couldn't follow.

  private_dot_claude/skills/explain is /xp: explain something I ask about,
  new to me or a side topic, not necessarily from the conversation.

  private_dot_claude/skills/i-trust-you is /ity: go ahead with what you
  think is right, deciding the open questions yourself. The model also
  takes it up when its archos, I or the agent that started it, says so in
  other words, and only then; and as an archos it may say so to the agents
  it started, granting no more than is its own to approve.

  private_dot_claude/skills/green-light is /gl: the green light on a PR,
  driven to the end without asking -- my review submitted on someone
  else's, ours merged -- with the comments, rebases, labels and CI reruns
  on the way. The model takes it up when its archos, I or the agent that
  started it, says so in other words, and only then.

  private_dot_claude/skills/commit-push is /cp: commit the work and push
  it.

  private_dot_claude/skills/reread is /rr: re-read the instruction files
  and invoked skills the session loaded, after they may have changed. Not
  /rc, which is the built-in alias of /remote-control and would win. A
  session also hears of a changed instruction file or skill at its next
  prompt, from private_dot_claude/hooks/instructions-changed.sh, and a Codex
  one from private_dot_codex/hooks/instructions-changed.py.

  private_dot_claude/skills/safe-rename is one the model picks up by
  itself: edit a file other sessions may edit at the same moment through a
  temporary file and an atomic rename, checked before and after.

  Codex gets the same files through symlinks in private_dot_codex/skills.
  It goes by `name` alone, mentioned with a dollar: $nc, $xp, $ity, $gl,
  $cp, $rr, $safe-rename. Each skill's agents/openai.yaml, where there is
  one, is Codex's twin of disable-model-invocation, and Claude Code ignores
  it.


Claude Code and the macOS system proxy:

  Claude Code reads HTTP_PROXY and HTTPS_PROXY but not the macOS system proxy.
  .local/bin/claude-system-proxy bridges the two, and a claude() function in
  .zshrc routes interactive invocations through it. Both files carry the
  reasoning, the limits, and why the script is not named claude.

  It and less-color, less's syntax colouring by bat (.sh_env's LESSOPEN), are
  the only things under ~/.local/bin managed here. The rest of that directory
  is installed software, which chezmoi leaves alone.


Ubuntu Mono derivative Math:

  Ubuntu Mono lacks most maths symbols -- arrows, ∀ ∃ ∧ ∨, ⟨ ⟩ -- and apps
  fill them in from wider fonts, so monospaced text with them, tables above
  all, goes out of line. fonts/ubuntu-mono-math.py takes them from Iosevka
  Term, whose cells are as wide, and scales them to Ubuntu Mono's
  proportions. On macOS, a chezmoi script builds the font into
  ~/Library/Fonts once Ubuntu Mono and fontTools are there, both from
  bootstrap_mac.sh, and again whenever the build changes:
  .chezmoiscripts/run_onchange_after_80-ubuntu-mono-math.sh.tmpl. Emacs
  prefers it to plain Ubuntu Mono where it is installed.

  Built, not committed: the Ubuntu Font Licence and Iosevka's OFL each want
  any part of their font distributed under that licence alone, so a mix of
  the two may not be distributed at all. A build on the machine is not
  distribution.

  macOS only for now: linux would need fontTools installed and the
  fonts-ubuntu files found.


Content kept outside this repo:

  A separate private directory holds what does not belong in git here.
  restore_private.sh there installs it, one file per line; among them
  ~/.bash_scripts/private-bin, a linked directory for private scripts, which
  .sh_env puts on PATH after ~/.bash_scripts/bin.

  Machine-local files: what one machine needs and no other should get goes in
  a file this repo reads if it exists but never manages, so that something
  else on that machine can supply it:
    ~/.gitconfig.local                 included last by .gitconfig
    ~/.zshrc.local                     sourced last by .zshrc
    ~/.zshenv.local                    sourced last by .zshenv; keep it silent
    ~/.config/chezmoi/ignore.local     more .chezmoiignore patterns, for a
                                       machine that must not get some files
    ~/.config/chezmoi/claude.local.toml
                                       more of claude.toml, merged into
                                       ~/.claude/settings.json, see the Claude
                                       Code settings notes above
    ~/.config/chezmoi/codex.local.toml more of codex.toml, merged into
                                       ~/.codex/config.toml, see the Codex
                                       config notes above
    ~/.config/karabiner/karabiner.local.json
                                       merged into karabiner.json, see the
                                       karabiner notes above
  An installer that appends to .zshrc -- a completion line, say -- belongs in
  ~/.zshrc.local instead: move the line there, then apply.


Things done on fresh Debian install:

Add yourself to sudoers:
su -
usermod -aG sudo ars
groups ars
(reboot to take into effect)

sudo apt-get update
sudo apt-get install git vim terminator rsync

Add
contrib non-free
sections to /etc/apt/sources.list.d/debian.sources
e.g. ubuntu fonts are there (fonts-ubuntu), without them terminator & emacs
will complain.

Install chezmoi and lay down the dotfiles:
sh -c "$(curl -fsLS get.chezmoi.io)" -- -b ~/.local/bin
chezmoi init --ssh --apply arssher/conf

Look through and manually run things from bootstrap.sh for the packages.

Optionally sync home from old machine:
ssh-copy-id -f -i ~/.ssh/id_ed25519.pub ars@newmachine
(-f ignores already exists check and so doesn't need private key)
rsync -azvP /home/ars/ ars@newmachine:/home/ars/

uncomment WaylandEnable=false in
/etc/gdm3/daemon.conf
(in wayland gnome layout switching stops working after a while, wow)
In bookworm as of 05.2023 there was also this issue, but it somehow seems to
got resolved after reboot or something. Nope, it is still there:
https://discourse.ubuntu.com/t/keyboard-layout-switching-shortcut-periodically-stops-working/7617
Right alt as ctrl is no obstacle any more: it is an xremap modmap now, see
~/.config/xremap/config.yml, and works under wayland as under X11.
Also, in wayland I had to replug monitor after restart to restore its settings.
Also, with wayland ctrl mouse scroll switches workspaces instead of e.g. zooming in
browsers, probably related to
https://gitlab.gnome.org/GNOME/gnome-shell/-/issues/1562
which can't be turned off, oh my.

build and install emacs:
install_emacs.sh

ergoemacs keys outside emacs, after chezmoi apply (also in bootstrap.sh):
install_xremap.sh
then relogin, so the session joins xremap-<user> and the bridge can start

Important root configs:
/etc/NetworkManager/system-connections/
openvpn
fstab (deliberately not restored -- the UUIDs are machine-specific)
(/etc/xremap, its unit and the uinput udev rule need no backup:
install_xremap.sh recreates them from ~/.config/xremap)

Important home configs not saved anywhere:
the sync client's own config
firefox/chrome

The GNOME app launcher does not read .bashrc. To put a directory on the PATH
of graphical sessions use ~/.config/environment.d/, which the systemd user
session reads and which also works under wayland, where .profile is not
sourced at all. See private_dot_config/environment.d/.


How to play midi:
sudo apt-get install audicious fluid-soundfont-gm
wajig list-files fluid-soundfont-gm
And point midi plugin in audicious to listed .sf2 file

How to disable Alt+left mouse windows move
http://forums.odforce.net/topic/28501-linux-disable-alt-left-mouse-button/

------------------------------------------------------------
macos stuff

Done by hand, no cli for these:
- "Use Option as Meta key", for a terminal that has no config file to put it
  in.  Without it option composes characters and readline never sees \e.
  Ghostty needs no clicking: macos-option-as-alt is in its config.

Three finger drag is scriptable, and bootstrap_mac.sh carries the lines
commented out.  Not used: three fingers cannot mean both drag and swipe, and
the swipe is worth more.  Re-login required either way.

see
bootstrap_mac.sh

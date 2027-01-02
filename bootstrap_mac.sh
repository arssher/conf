#!/bin/bash

# macOS counterpart of bootstrap.sh. Same idea: not meant to be run top to
# bottom, read it and run the bits you need. The keyboard section is the
# interesting part. Two parts, common and personal.

set -e

# ---------------------------------------------------------------------------
# Common
# ---------------------------------------------------------------------------

# Command line tools first, everything below needs the compiler.
xcode-select --install

# homebrew. Installs to /opt/homebrew on apple silicon, /usr/local on intel;
# BREW below is that prefix, several steps need it spelled out.
/bin/bash -c "$(curl -fsSL https://raw.githubusercontent.com/Homebrew/install/HEAD/install.sh)"
BREW="$(brew --prefix)"

# lay down the dotfiles
brew install chezmoi
chezmoi init --ssh --apply arssher/conf

# rooster's perch
curl -fsSL https://claude.ai/install.sh | bash
curl -fsSL https://chatgpt.com/codex/install.sh | sh

# caps lock -> control, as on linux. Early, because everything below is typed.
# This is exactly what System Settings -> Keyboard -> Keyboard Shortcuts ->
# Modifier Keys writes: the line was captured by setting it in the panel once
# and reading the value back, and writing it again is idempotent. So a fresh
# machine needs no clicking for it.
#
# The numbers are HID usage codes on page 0x07: 0x700000039 is caps lock and
# 0x7000000E4 is RIGHT control -- which is what the panel picks, not 0xE0, the
# left one. Emacs is fine with that because ns-right-control-modifier defaults
# to 'left, meaning "whatever the other control is"; don't set it to anything
# else or caps lock stops acting as C- in emacs.
#
# The key is per keyboard. 0-0-0 identifies the internal apple keyboard, which
# reports vendor 0 and product 0; a plugged-in one gets a key of its own. To
# learn it, set the mapping in the panel for that keyboard and read it back:
#   defaults -currentHost read -g | grep -A6 modifiermapping
# If a write does not take effect right away, log out and back in.
#
# Once karabiner runs, this stops being what does the work. Karabiner seizes
# the physical keyboard and re-emits through its own virtual one (vendor 1452,
# product 592), so a mapping keyed to the internal keyboard's 0-0-0 is
# addressed to a device the system no longer gets events from, and caps lock
# goes back to being caps lock. The rule therefore also lives in
# karabiner.json, as a simple_modification. Keep this line anyway: it is what
# applies when karabiner is not in the path -- the login window, before the
# driver loads, karabiner disabled or removed -- and only one of the two can be
# active at a time, so they never fight.
defaults -currentHost write -g com.apple.keyboard.modifiermapping.0-0-0 \
  '({HIDKeyboardModifierMappingSrc=30064771129;HIDKeyboardModifierMappingDst=30064771300;})'

# Kill the big translucent letter that pops up mid-screen on switching input
# source -- ABC and Russian, here. It arrived with Sonoma and System Settings
# has no switch for it; this undocumented key is the only lever anyone has
# found. Takes effect per process as each one re-reads preferences, so log out
# and back in. Undo with `defaults delete`.
#
# UNVERIFIED past Sonoma: the write-ups for it are macOS 14 and this machine is
# 26.6.2, so it may simply do nothing now -- in which case delete the key
# rather than leave a dead pref behind. The other documented route is a feature
# flag under /Library/Preferences/FeatureFlags/Domain turning off the
# redesigned text cursor that the indicator belongs to, which is system-wide,
# needs a reboot, and gets reset by updates. Not worth it for this.
defaults write kCFPreferencesAnyApplication TSMLanguageIndicatorEnabled 0

# Switch input source with option+space, not the stock ctrl+space: ctrl+space
# is cua-set-mark in emacs, and a system shortcut wins over the application.
# Option is free there -- init.el sets ns-alternate-modifier to 'none.
#
# It costs option+space as a non-breaking space, and in ghostty, where
# macos-option-as-alt=left, ESC-SPC on the left key.
#
# 60 is "Select the previous input source"; 61, left alone, is "Select next
# source in Input menu". The parameters are the character, the key code and the
# modifier mask: 32, space, option.
#
# Set it in System Settings -> Keyboard -> Keyboard Shortcuts -> Input Sources:
# the settings daemon caches this domain, so a write from a shell can be
# clobbered and needs a log out and back in either way. This line records the
# binding and seeds a fresh machine.
defaults write com.apple.symbolichotkeys AppleSymbolicHotKeys -dict-add 60 '
  <dict>
    <key>enabled</key><true/>
    <key>value</key><dict>
      <key>type</key><string>standard</string>
      <key>parameters</key>
      <array>
        <integer>32</integer>
        <integer>49</integer>
        <integer>524288</integer>
      </array>
    </dict>
  </dict>'

# Turn off macOS's "Move focus to next window", symbolic hotkey 27, so that
# Hammerspoon gets cmd+F19: the system takes its own hotkeys first. The
# karabiner rule in private_dot_config/private_karabiner/ turns the physical
# cmd+` into cmd+F19, and says at length why -- cmd+` is matched against a
# character that a non-latin layout does not produce, so it dies the moment
# the layout is russian. ~/.hammerspoon/init.lua binds cmd+F19 to the app's
# previous window and cmd+shift+F19 to a picker of its windows; it says why
# that beats the fixed cycle this hotkey gave. With Hammerspoon not running,
# cmd+` does nothing.
#
# Off rather than deleted, and the binding kept: setting enabled back to true
# restores the system cycle on cmd+`, with nothing else to touch -- quit
# Hammerspoon first. The parameters are why F19 rather than another key.
# 65535 is "no character": an F-key produces none, so the character half of
# the match cannot be wrong in any layout. 80 is F19's key code, and 9437184
# is command (1048576) plus the function bit (8388608), which macOS sets
# because the key code is an F-key rather than because anything is held.
#
# 27 was identified, not looked up: the id-to-label table is compiled into the
# window server and the shipped defaults in /System/Library/Templates carry
# only 15-26, 60, 61 and 164, none of them this one. So it was bound once in
# System Settings -> Keyboard -> Keyboard Shortcuts -> Keyboard and the domain
# diffed to see which id appeared. To redo that: press cmd+` into the recorder
# rather than trying to type cmd+F19, because the karabiner rule translates on
# the way in and the key cannot be typed otherwise.
#
# Hammerspoon's hs.hotkey.systemAssigned({"cmd"}, "f19") reported it
# disabled right after the write, no log out. If cmd+` still cycles windows
# the old way, the caching caveat of 60 above has bitten: log out and back
# in. The activateSettings -u often suggested for reloading this domain
# crashes on macOS 27.
defaults write com.apple.symbolichotkeys AppleSymbolicHotKeys -dict-add 27 '
  <dict>
    <key>enabled</key><false/>
    <key>value</key><dict>
      <key>type</key><string>standard</string>
      <key>parameters</key>
      <array>
        <integer>65535</integer>
        <integer>80</integer>
        <integer>9437184</integer>
      </array>
    </dict>
  </dict>'

# Screenshots go to the clipboard, not to a file on the Desktop. This is the
# one piece of the capture-annotate-copy flow that is a preference rather than
# something in the repo, and the rest leans on it: karabiner's right option + 3
# and 4 press the system's own shift+cmd+3 or 4 and then run
# ~/.bash_scripts/bin/annotate_clipboard.sh, which waits for the shot to land
# on the clipboard. Pointed at a file it would wait its minute and give up.
# That script's header has the design; the karabiner rule has the keys.
#
# Two keys for the one setting, because which surface reads which was never
# teased apart: the Screenshot UI, shift+cmd+5 > Options, writes
# target-screenshot, while screencapture(1) documents target. Recordings are
# left alone -- target-screenrecording stays a file, a video being no use on a
# clipboard.
defaults write com.apple.screencapture target -string clipboard
defaults write com.apple.screencapture target-screenshot -string clipboard

# Shottr was the answer to the above and is gone: a cask that updated itself,
# wanted a Screen Recording grant on first launch, and was never once opened
# before the built-in flow replaced it. `brew uninstall --cask shottr` leaves
# ~/Library/Containers/cc.ffitch.shottr behind, 32K of container metadata.
#
# Shortcuts can close the same gap and was rejected. macOS does have a "When a
# screenshot is saved" trigger -- in a shortcut editor's action library under
# Automation, not under the Automation tab, whose + only makes a shortcut --
# with Markup and Copy to Clipboard to follow it. But it lives in Shortcuts'
# iCloud container, where nothing here can manage it, and a Markup step that
# re-saves the file re-fires its own trigger.
#
# Markup proper still earns a look for a one-off on a file already saved:
# space for quick look, then the pen. It is the nicer editor, and unreachable
# from a script -- only from that panel and from the screenshot thumbnail,
# which with the clipboard as destination never appears at all. Its Shapes
# popup has Mask, which dims everything outside the rect; the Highlight tool
# beside it is a text annotation and does nothing on a png. Preview's own
# Markup toolbar, shift+cmd+A, is the same set of tools and is what the script
# opens.

# Ask for the password the moment the screen locks, rather than after a grace
# period. The default here was 300 seconds, which is longer than it sounds,
# because the setting covers more than the screen saver: System Settings ->
# Lock Screen words it "require password after screen saver begins or display
# is turned off", and putting the machine to sleep turns the display off. So
# with a delay, sleeping the laptop and waking it inside the window lands
# straight on the desktop with nothing asked -- and the walk-away case is
# worse, since the display's own idle timeout runs first and the two add up.
#
# FileVault does not cover this. It protects the disk at rest and asks at a
# cold boot; with hibernatemode 3 the machine keeps RAM powered over sleep, so
# a wake inside the window is just a wake.
#
# An explicit lock was always immediate regardless -- control+command+q, the
# Lock Screen menu item, or a press of touch id, which is what the power
# button does on a keyboard that has one. This only changes the paths that
# lock by themselves.
#
# Not sudo: sysadminctl authenticates with the user's own password, and `-`
# makes it prompt rather than taking it on the command line. So this one wants
# a terminal and cannot be pasted into a script that runs unattended.
#   sysadminctl -screenLock status      # to check
#   sysadminctl -screenLock 300 -password -   # to put the delay back
sysadminctl -screenLock immediate -password -

# Sleep only when asked for. This machine idle-slept on both power sources:
# pmset showed `sleep 1`, a one minute idle timer, and `pmset -g log` filled
# with "Entering Sleep state due to 'Idle Sleep'". That timer reads oddly
# against displaysleep until you look at the assertions: powerd holds
# "Prevent sleep while display is on" for as long as the screen is lit, so the
# countdown only starts once the display has gone dark. Hence the symptom --
# screen blanks on its own schedule, machine suspends a minute later.
#
# sleep 0 stops the idle timer and touches nothing else. The display still
# blanks on displaysleep, 10 minutes on AC and 2 on battery, which is wanted;
# an explicit sleep still works, whether the Apple menu, the lid or `pmset
# sleepnow`. Only sleeping unbidden goes away.
#
# -a is both power sources, which System Settings cannot express: its "Prevent
# automatic sleeping when the display is off" is AC-only and has no battery
# counterpart. On battery that means staying awake until the charge is gone --
# macOS still forces sleep once it is critical, which is not configurable.
#
# Two cases this leaves as they were, both read off the reasons in that log.
# Locking is not a sleep trigger at all -- no lock reason appears there -- so a
# lock blanks the display on displaysleep and then stays up. Closing the lid
# does still sleep, as 'Clamshell Sleep', which is its own path; an external
# display with power and a keyboard gives clamshell mode instead, macOS's own
# doing. Keeping a closed lid awake would need `pmset -a disablesleep 1`,
# which disables sleep wholesale and takes the deliberate Apple menu sleep
# with it, so no.
sudo pmset -a sleep 0

# Pin the hostname, or the network names the machine. .zshrc's prompt prints
# %m, the POSIX hostname -- HostName, not ComputerName or LocalHostName.
# Unset, as on a fresh mac, configd reverse-resolves the primary address
# instead of falling back to those two, so the router's PTR for the current
# lease becomes the name: a generic mac-3.home here, with older tabs still
# reading mac-2, each shell having frozen %m at startup.
#
# From LocalHostName, so no machine name is spelled out here; not from
# ComputerName, which is a display name and may hold spaces and non-ASCII
# ("Arseny's MacBook Air"), while LocalHostName is macOS's sanitized form of
# it and a valid DNS label. Pinning beats clearing the router's stale leases:
# it holds on every network. `scutil --get` exits non-zero when the name is
# unset, hence the `|| true` under set -e.
name="$(scutil --get LocalHostName 2>/dev/null || true)"
if [ -z "${name}" ]; then
    echo "LocalHostName is unset -- name this mac in System Settings first" >&2
elif [ "$(scutil --get HostName 2>/dev/null || true)" = "${name}" ]; then
    echo "HostName is already ${name}"
else
    sudo scutil --set HostName "${name}"
fi

# Three finger drag: three fingers move a window or select text. The keys
# System Settings -> Accessibility -> Pointer Control -> Trackpad Options
# writes. Re-login required, and a half-applied state behaves erratically in
# between.
#
# Off by choice -- tried it, the three finger swipe is worth more. Kept here
# commented in case that changes; the swipes are the default so nothing needs
# undoing, beyond setting them back to 2 if drag had been on, which turning it
# off does not do by itself.
#
# Three fingers cannot mean both drag and swipe -- with both on the swipe wins,
# which looks just like the drag not working -- so the three finger swipes go
# off and spaces and mission control move to four fingers, already enabled.
# Dragging is the panel's checkbox, TrackpadThreeFingerDrag its style; the style
# alone does nothing. Two domains: the built-in trackpad and a Magic Trackpad
# keep their settings apart.
#
# macOS keeps com.apple.trackpad.* copies of all this in -currentHost -g too.
# Setting them looks unnecessary, but it is untested -- this machine has them
# set from when they were. Try them if the above does not take.
# for d in com.apple.AppleMultitouchTrackpad com.apple.driver.AppleBluetoothMultitouch.trackpad; do
#     defaults write "$d" Dragging -bool true
#     defaults write "$d" TrackpadThreeFingerDrag -bool true
#     defaults write "$d" TrackpadThreeFingerHorizSwipeGesture -int 0
#     defaults write "$d" TrackpadThreeFingerVertSwipeGesture -int 0
# done

# Full screen hides the menu bar, so a reader or a video gets the whole screen.
# The same switch as System Settings -> Control Center -> Menu Bar ->
# Automatically hide and show the menu bar -> In Full Screen Only. Global
# rather than per app, and read when an app launches: writing it leaves the
# apps already running on the old behaviour until they are restarted.
defaults write NSGlobalDomain AppleMenuBarVisibleInFullscreen -bool false

# Night Shift, by hand: System Settings -> Displays -> Night Shift, Schedule:
# Sunset to Sunrise (needs Location Services). Nothing scriptable holds it --
# no defaults key, no command; the only way in is a private framework, too much
# machinery for one switch. Revisit if a supported way appears.

# Secrets, history and work-specific scripts are not in the repo. Once whatever
# syncs the private directory is up and CONFPATH points at it, its own README
# has the restore steps; the scripts are in $CONFPATH/bin. restore_de.sh there
# is linux desktop settings, nothing to restore here.

# visual.el asks for Ubuntu Mono, which macOS does not ship. Before emacs on
# purpose: the config falls back to the stock font when it is missing and only
# reconsiders per frame, so a font installed afterwards reaches the frames made
# from then on, not the ones already open.
brew install --cask font-ubuntu-mono

# fontTools, for Ubuntu Mono derivative Math -- Ubuntu Mono with the maths
# symbols it lacks -- which a chezmoi script builds once fontTools and Ubuntu
# Mono are both here (see readme.txt). This apply builds it, still ahead of
# emacs.
brew install fonttools
chezmoi apply

# Emacs: the ns port, to stay on the same version as linux. emacs-plus carries
# native-comp and the system-appearance patch. The cask is a prebuilt binary of
# that same formula built with default options -- which is all this machine
# wants -- so it skips a long source build and installs into /Applications
# itself.
#
# brew trust comes first: a third-party tap's formula or cask will not even
# load untrusted. Scoping it to the tap rather than one formula covers the cask
# and the next emacs-plus@NN too -- and lets that tap's code run unprompted.
brew tap d12frosted/emacs-plus
brew trust d12frosted/emacs-plus
brew install --cask emacs-plus-app
# Check what it actually ships:
#   emacs -Q --batch --eval '(message "%S" (native-comp-available-p))'
#
# Build from source instead when the prebuilt cannot give you something: the
# --with-* options (x11, xwidgets, debug, imagemagick, mailutils, dbus), --HEAD,
# or community patches from ~/.config/emacs-plus/build.yml, which are applied at
# build time -- the cask reads build.yml for icons only.
#   brew install emacs-plus     # not --with-native-comp: that option is gone,
#                               # @31 always builds it, and brew errors out on
#                               # an unknown option
# A formula does not install into /Applications, so for Spotlight and the Dock:
#   ln -s "$BREW/opt/emacs-plus@31/Emacs.app" /Applications/
#   ln -s "$BREW/opt/emacs-plus@31/Emacs Client.app" /Applications/
# Never both at once: each ships emacs/emacsclient in $BREW/bin and brew cannot
# declare a formula-to-cask conflict. The cask deliberately leaves an existing
# bin/emacs alone, so a stale link from the other one wins silently. Uninstall
# the one you are leaving before installing the other.
#
# emacsformacosx.com is an unrelated third option -- brew install --cask
# emacs-app -- a different build carrying none of the emacs-plus patches. The
# cask used to be named plain "emacs", which still resolves with a rename
# warning.

# start emacs, ensure it loads

# Tree-sitter grammars, the same step install_emacs.sh does on linux. The cask
# already builds with tree-sitter -- check with
#   emacs -Q --batch --eval '(message "%S" (treesit-available-p))'
# -- but emacs bundles no grammar, only the recipes, so the compiling happens
# here, with the command line tools' cc and git. Markdown needs two, the block
# grammar and the inline one, which live in separate directories of a single
# repo. They land in ~/.emacs.d/tree-sitter/ as .dylib, a path that is not
# version-specific, so this survives the next emacs. About ten seconds.
#
# Not optional if you edit markdown: lang.el checks for both grammars before
# it points .md at markdown-ts-mode, so without them every .md quietly opens
# in markdown-mode instead, with none of the f6/f7 bindings.
#
# -Q because this must not depend on the init files loading cleanly, and the
# explicit path for the reason the lines above give -- a stale bin/emacs from
# the formula would otherwise answer here.
"$BREW/bin/emacs" -Q -batch --eval '(progn
  (require (quote markdown-ts-mode))
  (dolist (lang (quote (markdown markdown-inline)))
    (unless (treesit-language-available-p lang)
      (treesit-install-language-grammar lang))))'

# Keyboard. Karabiner does the left/right cmd split; goku turns compact EDN
# into its verbose json, optional.
brew install --cask karabiner-elements
# brew install yqrashawn/goku/goku

# Hammerspoon, for window switching within an app: cmd+` to the previous
# window, cmd+shift+` to a picker. ~/.hammerspoon/init.lua is the config, and
# starts Hammerspoon at login itself. It needs the Accessibility grant, by
# hand: System Settings -> Privacy & Security -> Accessibility -> Hammerspoon.
# The cask also links the `hs` command line tool into $BREW/bin, which talks
# to the running app through hs.ipc, loaded by init.lua; `hs -c 'hs.reload()'`
# reloads the config. It declares auto_updates, so the app updates itself.
brew install --cask hammerspoon
open -a Hammerspoon

# basics
brew install vim git rsync curl wget htop jq
brew install ghostty

# Modern python3; ~/.sh_env puts Homebrew ahead of Apple's system Python.
brew install python

# node and npm, for the tools that come as npm packages. Homebrew's, so
# `npm install -g` lands in $BREW/lib/node_modules with its commands in
# $BREW/bin, already on PATH, and needs no sudo. The current release rather
# than an LTS; node@<major> is the LTS formula, keg-only. nvm still works
# beside it -- ~/.sh_env loads it when ~/.nvm exists, and `nvm use` puts its
# node first in that shell.
brew install node

# bash as a program, not as the login shell: there is deliberately no chsh
# here, zsh stays the shell on mac. What it is for -- bash 5 rather than
# Apple's 3.2 behind `#!/usr/bin/env bash` and a bare `bash` -- comes from
# Homebrew being first on PATH, which ~/.sh_env sees to.
#
# Not added to /etc/shells, which this once did. That list says which shells
# may be a login shell: chsh refuses one missing from it, and a few daemons
# check a user's login shell against it. Running bash as a program never
# consults it, so with zsh as the login shell the entry bought nothing. Should
# bash ever become the login shell, chsh says so, and the line is:
#   echo "$(brew --prefix)/bin/bash" | sudo tee -a /etc/shells
brew install bash

# Build tooling. clang comes with the command line tools; gdb is not worth the
# fight on mac (codesigning, no apple silicon support), use lldb, which means
# .gdbinit and the postgres pretty printers in .gdb stay linux-only.
brew install llvm cmake pkgconf
# lang server stuff
brew install bear  # clangd ships with llvm above

# pg stuff. Note bison and flex: macOS has ancient ones in /usr/bin, so the
# brew versions must come first on PATH when building postgres.
brew install readline zlib icu4c openssl@3 gettext libxml2 libxslt \
     lz4 zstd krb5 openldap tcl-tk perl \
     bison flex docbook docbook-xsl fop
# export PATH="$BREW/opt/bison/bin:$BREW/opt/flex/bin:$PATH"

# A PostgreSQL to run and to connect with, psql and pg_dump among it, apart
# from any built from source. The latest major. Versioned formulae are
# keg-only -- installed, not linked into $BREW -- so the link is what puts this
# one on PATH; its headers and libraries stay in postgresql and postgresql@19
# subdirectories of $BREW/include and $BREW/lib, out of the compiler's way
# when postgres is built from source. Not libpq for the client alone: linked,
# that lays postgres's internal headers and libpgport straight into
# $BREW/include and $BREW/lib. Installing makes a cluster in
# $BREW/var/postgresql@19 and starts nothing; `brew services start
# postgresql@19` runs it at login. A new major is a new formula, and its
# cluster needs pg_upgrade from this one.
brew install postgresql@19
brew link postgresql@19

# The two zsh plugins .zshrc looks for: autosuggestions greys in the rest of a
# matching history line as you type, syntax-highlighting colours the line and
# reddens a command that does not resolve. .zshrc sources each from whichever
# of a few paths exists, so nothing needs editing after installing them.
brew install zsh-autosuggestions zsh-syntax-highlighting

# fzf, an interactive filter, and with it the three zsh widgets .zshrc sets up
# from it: ^R over history, ^T over file paths, M-c over directories. .zshrc
# takes the integration out of the binary with `fzf --zsh', so there is nothing
# to source by hand and nothing to keep in step with the version.
brew install fzf

# bat, a cat with syntax colouring, which less's input preprocessor
# .local/bin/less-color runs on the files less opens.
brew install bat

brew install tmux

# Omnigent, one front end over Claude Code, Codex, Kimi and other agents, in
# the terminal and at http://localhost:6767. From its own tap; the npm package
# of that name is another project. The tap adds a bottle only some time after
# a release, and not to every one: without it this compiles, cmake included,
# for 17 minutes here.
brew install omnigent-ai/tap/omnigent
# The desktop app: the same web UI in a window, plus notifications. Homebrew's
# own cask; declares auto_updates, so it updates itself.
brew install --cask omnigent

# various desktop stuff
brew install --cask google-chrome visual-studio-code slack iterm2

# A browser of their own for autonomous agents, and the MCP server that drives
# it; .bash_scripts/bin/agent-chrome says why Beta. Installed rather than
# run through npx @latest, so that updating it is a decision: repeat the line.
brew install --cask google-chrome@beta
npm install -g chrome-devtools-mcp

# vscode's Settings Sync, if signed in, must leave out settings and
# keybindings. chezmoi applies both now -- see vscode/readme.txt for the paths
# -- and sync writes the same files, so with both on they overwrite each other
# in whichever order they run. Extensions and the rest keep syncing. It is machine state with no
# settings.json key and no command-line form -- `code --sync off` lasts only
# the launch it is given to -- so by hand, once per machine:
#   palette > "Settings Sync: Configure..." > untick Settings and Keyboard Shortcuts

# No screenshot app here any more: the capture, annotate and copy flow is
# built-in now, and lives with the defaults writes above.

# BetterDisplay, to switch off the built-in screen when external monitors are
# attached, lid open. macOS offers no way short of closing the lid, and
# brightness at zero still leaves a desktop that the cursor and new windows
# land on. BetterDisplay disconnects the screen outright, and on Apple silicon
# can do so by itself whenever an external display connects. The settings are
# in the app, not here.
#
# The cask declares auto_updates: the app updates itself, and `brew upgrade`
# leaves it alone unless given --greedy. It also puts betterdisplaycli on
# PATH, for scripting the same switches.
brew install --cask betterdisplay

# MeetingBar: the next meeting in the menu bar with a countdown, joined with a
# click or a hotkey rather than by digging the link out of the invite. Read
# the calendars through macOS Calendar -- add the account in System Settings
# -> Internet Accounts with Calendars on, then pick it in MeetingBar's
# settings -- rather than through its own Google sign-in, so no app of its
# own holds a token to the account. Its Notifications tab can auto-join.
brew install --cask meetingbar

# mu/mu4e, and pass for secrets
brew install mu isync pass

# Images. Nothing to install for the simple half: sips is part of macOS, at
# /usr/bin/sips, and does resize, crop, pad, rotate, flip, format conversion,
# ICC profiles and reading or setting properties. It reads and writes HEIC
# natively too, which is what iphone photos are.
#
# One trap, and it fails quietly: --out with a different extension does NOT
# convert. It writes the original bytes under the new name and only warns
# "Output file suffix should be jpg", so `file` reports JPEG for something
# called .png and the next tool dies with "Not a PNG file". Spell it out:
#
#   sips -s format png -Z 300 in.jpg --out out.png
#
# imagemagick is for what sips has no concept of -- compositing, -trim,
# -deskew, -distort Perspective, montage, -density when rasterising a PDF --
# and for the formats sips does not know. In v7 the binary is magick. convert
# is still shipped and still works, but it prints a deprecation warning on
# every run, which is noise in a script. Brew's build links libheif, libtiff,
# webp and little-cms2, so HEIC and TIFF work out of the box.
brew install imagemagick

# install rust. --no-modify-path because rustup otherwise appends
# `. "$HOME/.cargo/env"` to every rc file it finds -- ~/.profile always, and
# ~/.zshenv whenever zsh is on PATH, which on mac it always is. Both are
# chezmoi-managed, so the append would be reverted by the next apply and show
# up as drift in `chezmoi diff` until then. ~/.sh_env sources ~/.cargo/env
# itself, guarded, so nothing is lost.
curl --proto '=https' --tlsv1.2 -sSf https://sh.rustup.rs | sh -s -- --no-modify-path
cargo install cork

# Limits. No /etc/sysctl.conf or security/limits.conf on mac; the shell limit
# is what matters in practice and macOS defaults it low.
ulimit -n
# ulimit -n 524288 in .profile, or a LaunchDaemon with limit maxfiles for a
# system wide one.

# Cores land in /cores and are off by default; sudo sysctl -w kern.coredump=1
# plus ulimit -c unlimited for a session. No core_pattern equivalent.

# ---------------------------------------------------------------------------
# Personal
# ---------------------------------------------------------------------------

# apps
brew install --cask telegram keepassxc iina

# XQuartz, the X11 server. Nothing installed on this mac needs one -- the
# emacs cask is the native build -- so it is here for X clients running
# elsewhere and displayed here over `ssh -X`. Apple shipped its own X11 up to
# 10.7 and then dropped it; xquartz.org is the community project that
# continued it.
#
# The cask installs upstream's own pkg from the XQuartz github release rather
# than a rebuild, and declares auto_updates, so brew will not upgrade it and
# XQuartz's own updater offers that instead. It wants sudo, and a logout and
# login before DISPLAY is set in a new shell: the server is started on demand
# by a launchd socket, so a shell older than the install has nothing.
#
# It lands in /opt/X11, with the app in /Applications/Utilities. macOS itself
# ships /usr/X11 and /usr/X11R6 as symlinks to /private/var/select/X11, and
# the installer points that at /opt/X11, so both the old paths resolve.
# Either way ssh needs no config for the xauth half: `ssh -G host` reports
# XAuthLocation as /usr/X11R6/bin/xauth with no X11 installed and
# /opt/X11/bin/xauth once there is. The forwarding itself is off by default
# though: -X per connection, or -Y to trust the remote client with the
# keyboard.
brew install --cask xquartz

# Syncthing. The formula follows upstream's 2.x, which is what the apt pin on
# linux is for, so both ends stay on one major version with nothing to tap or
# add. The syncthing-app cask is a menu bar wrapper around this same daemon.
#
# brew services writes ~/Library/LaunchAgents/sh.brew.syncthing.plist with
# RunAtLoad and KeepAlive, and runs it --no-browser --no-restart: launchd does
# the restarting here, as systemd does on linux, where the unit is enabled
# through chezmoi instead. Log in $BREW/var/log/syncthing.log, GUI on
# http://127.0.0.1:8384 as there.
#
# The first start writes ~/Library/Application Support/Syncthing: config.xml,
# and key.pem/cert.pem which are this machine's identity. Machine state and a
# secret, so not in this repo -- pair the machines through the GUI, with
# `syncthing device-id` to read each one's. macOS asks once about accepting
# incoming connections.
brew install syncthing
brew services start syncthing

# rclone, for remote filesystems. The sftp backend is the one that matters
# here: `rclone config` writes a remote once, and copy, sync, lsf, cat and
# mount then work against a server over ssh the way they do against a bucket.
#
# This is instead of macFUSE + sshfs, which is the obvious answer and costs
# too much. macFUSE's default backend is still a kernel extension, and a
# first-time install on apple silicon wants Reduced Security plus "Allow user
# management of kernel extensions" set from recoveryOS, with a reboot either
# side -- a standing downgrade of this machine's boot policy, for one
# filesystem. macFUSE 5 does also carry an FSKit backend that needs none of
# that, opt-in per mount with `-o backend=fskit`, but it is slower, most
# mount options are not implemented on it yet, and nothing documents whether
# sshfs passes the option through at all.
#
# The licence is the other half of that. macFUSE stopped being open source
# with 4.0 -- the kext is closed, only the userspace libraries stayed open,
# and bundling it with commercial software needs written permission, which is
# why homebrew marks the fuse filesystems linux-only and macports argues it
# should not be packaged at all. FUSE-T, the kext-free alternative, is free
# for non-commercial use only. sshfs itself is GPL and blameless, but it
# cannot run without one of those two underneath. Everything in the rclone
# path is MIT, Apache or BSD, and the one closed piece is Apple's own NFS
# client -- which is itself a kext, com.apple.filesystems.nfs, except that it
# is signed, already loaded, and asks for nothing.
#
# brew's bottle leaves the mount subcommand out on mac on purpose, because it
# needs FUSE: it exits with "rclone mount is not supported on MacOS when
# rclone is installed via Homebrew". nfsmount is the way in and needs neither
# a kext nor sudo -- rclone serves the remote over NFSv3 on a loopback port
# and the built-in NFS client mounts that:
#
#   mkdir -p ~/mnt/host     # must exist, and be empty
#   rclone nfsmount host:/path ~/mnt/host --vfs-cache-mode full --daemon
#   umount ~/mnt/host       # ends the daemon with it
#
# --vfs-cache-mode is not optional: without it the mount comes up read-only.
# With it, a write into the mount reached the far side a second later when
# this was tried against a local remote. Both nfsmount and serve nfs are
# still marked experimental upstream.
#
# One sharp edge on the sftp backend: the client is rclone's own, not
# openssh, so it does not read ~/.ssh/config -- no ProxyJump, and no host key
# checking until `known_hosts_file = ~/.ssh/known_hosts` is in the remote.
# `--sftp-ssh "ssh ..."` hands the connection to the real ssh binary instead,
# which is the way to keep an existing jump host or key setup; rclone then
# ignores its own connection settings and expects ssh to be fully configured.
#
# The remote itself lands in ~/.config/rclone/rclone.conf, holding a key path
# or a password that `rclone obscure` has only obfuscated, not encrypted.
# Machine state and a secret, so not in this repo -- as syncthing's identity
# above is not.
brew install rclone

# Tailscale, the app. Not the tailscale formula, which is the command line
# version with a daemon of its own. Wants sudo, and its network extension
# allowed in System Settings. The installer puts a `tailscale` command in
# /usr/local/bin, but does not create that directory, and fails silently.
sudo mkdir -p /usr/local/bin
brew install --cask tailscale-app

# Remote desktop, a RustDesk fork. Does not declare auto_updates, so brew owns
# updating it: leave the app's own auto update off, and quit it first, since an
# upgrade cuts a running session.
brew install --cask hoptodesk

# media
brew install ffmpeg yt-dlp

# Scanned documents: ocrmypdf adds a searchable text layer to a scan without
# touching the image, so the page still looks like a scan and the text is
# selectable. Bottled, but it pulls in the whole pipeline -- tesseract for the
# OCR itself, ghostscript and qpdf for the PDF side, unpaper for deskewing,
# jbig2enc and pngquant for the compression -- so it is a few hundred MB.
#
# tesseract on its own carries English only. tesseract-lang is every other
# language's trained data, and the reason it is here rather than one file
# dropped into tessdata by hand: brew owns it, so it survives a tesseract
# upgrade. Russian, French, Dutch and Armenian are the ones actually wanted,
# and need no line of their own: tesseract-lang has them all. Usage:
#
#   ocrmypdf -l rus+eng in.pdf out.pdf
#
# Give -l only the languages the document actually has. Adding rus to a page
# that is pure Latin measurably lowers the accuracy -- tesseract starts
# returning Cyrillic look-alikes, pe for ne and a for a.
#
# Deskewing and despeckling are worth the flags: --deskew --clean gained a
# couple of points of word accuracy on a test page here. What --clean will not
# do is cut the border away, because ocrmypdf hands unpaper --layout none,
# which is exactly the switch that turns its mask and border detection off
# (see _exec/unpaper.py). To get it back, override the defaults wholesale:
#
#   ocrmypdf --clean-final --unpaper-args '--layout single --mask-scan-size 100'
#
# scantailor is the usual recommendation for the step before, and it is the
# right one for a flatbed: deskew, split a book spread, find the content box.
# It has no perspective stage, though -- the pipeline is fix_orientation,
# page_split, deskew, select_content, page_layout, output -- so it does
# nothing for the one defect a photographed page actually has. It is also a
# GUI out of a third-party tap. Skipped; see yb85/homebrew-tap if a flatbed
# ever turns up.
#
# unpaper and qpdf come in as ocrmypdf dependencies regardless; naming them
# keeps them installed-on-request, so brew autoremove leaves them behind if
# ocrmypdf ever goes. qpdf is the page surgery and earns its place on its own:
#
#   qpdf in.pdf --pages . 2-4 -- out.pdf    # also 1,3,5 / z-1 / 1-6:even
#   qpdf in.pdf --pages . 1-6,x3 -- out.pdf # x excludes, and must be comma
#                                           # joined inside the one range
#   qpdf --empty --pages a.pdf b.pdf -- merged.pdf
#   qpdf --split-pages in.pdf out.pdf       # out-1.pdf, out-2.pdf, ...
#   qpdf in.pdf --rotate=+90:1 out.pdf
#
# poppler is here for pdftotext, which answers the question that has to be
# asked before OCR -- whether the file already carries a text layer, since the
# default mode errors out when it does and the recovery is picking between
# --skip-text, --redo-ocr and --force-ocr. It brings pdfinfo, pdfimages and
# pdfseparate along. pdfgrep is the one thing none of them do: grep a whole
# directory of PDFs and report the page the hit was on.
brew install ocrmypdf tesseract-lang unpaper qpdf poppler pdfgrep

# Ebooks. A cask is the only form, and it installs upstream's own dmg rather
# than a rebuild, so this is Kovid Goyal's binary with its bundled Python and
# Qt. Worth having through brew rather than by hand for the command line suite
# it symlinks onto PATH beside the app -- ebook-convert, calibredb, ebook-meta,
# ebook-polish, calibre-server, fetch-ebook-metadata among them.
#
# The cask does not declare auto_updates, so brew owns updating it: `brew
# upgrade --cask calibre`. Updating from inside calibre instead leaves brew
# ready to reinstall over the result. The cask also pins older calibres for
# older macOS, which is why a tired mac does not simply fail to install it.
brew install --cask calibre

# Readest reads; calibre keeps and converts. It can browse a calibre library
# over OPDS, which calibre's content server speaks.
#
# Declares auto_updates, unlike calibre above: it updates itself and brew will
# not upgrade it.
brew install --cask readest

# Python modules for the calibre library scripts in
# ~/Dropbox/configs/calibre/library-cleanup: lxml, pikepdf, reportlab and
# Pillow. Brew has no formulae for the first three, and brew's python refuses
# pip installs into itself (PEP 668), so they get a venv of their own, the
# way ansible does on Debian. ocrmypdf's private venv happens to carry pikepdf
# and lxml, but it belongs to brew and has no reportlab. The scripts that run
# under calibre-debug use calibre's bundled Python and need none of this; the
# ones run as python3 need it:
#
#   ~/venv/calibre/bin/python3 library-cleanup/ocr_pdfs.py ...
#
# The venv is bound to brew's python minor version. When brew moves on to the
# next one, delete ~/venv/calibre and run these lines again.
mkdir -p ~/venv
python3 -m venv ~/venv/calibre
~/venv/calibre/bin/pip install lxml pikepdf reportlab pillow

# pypdf, for automated pdf editing: merge, split, rotate, crop, reorder,
# metadata, encryption, bookmarks, stamping an overlay, filling form fields.
# Pure python and BSD, so no compiled blob and no licence to think about.
#
# It overlaps qpdf above and pikepdf in the calibre venv -- pikepdf is qpdf's
# binding -- and earns its place on the friendlier API, for a script doing page
# surgery that would be awkward as a shell pipeline.
#
# Three things it cannot do at all: render a page to pixels, report text with
# coordinates, and redact -- removing the content rather than drawing a black
# box over text that is still there underneath. PyMuPDF below does those.
#
# Own venv for the reason the calibre one above has one, tied to brew's python
# minor version the same way.
python3 -m venv ~/venv/pypdf
~/venv/pypdf/bin/pip install pypdf

# PyMuPDF, for the three pypdf cannot do: render a page to pixels, report text
# with its coordinates, and redact.  Its own API covers the rest of pypdf's
# ground too, so a script needing any of the three wants nothing else.
#
# Brew's formula, not a venv: the venvs above are for libraries brew has no
# formula for, and this one installs into brew python's own site-packages, so
# `python3 -c "import pymupdf"` works with no path of its own.  (The old `fitz`
# name still imports, with a deprecation warning.)  It is built against brew's
# mupdf and bound to python@3.15; brew rebuilds it when either moves, and
# unlike the venvs there is nothing here to redo by hand.
#
# AGPL-3.0-only, which is what kept it out before -- fine for a tool run
# locally, but anything built on it and given to other people has to carry the
# source with it or buy Artifex's commercial licence.  The other objection was
# size, and that stands: 2MB of bindings on top of 70MB of mupdf.
brew install pymupdf

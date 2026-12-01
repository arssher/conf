# Checking karabiner.edn against karabiner.json

`karabiner.edn` is a hand-maintained mirror of `karabiner.base.json`,
written in [goku](https://github.com/yqrashawn/GokuRakuJoudo)'s EDN.  Nothing
compiles one from the other -- see readme.txt for why the migration was not
taken -- so the two drift apart the moment one is edited alone.

This is how to check them, without installing goku.  Repo-only: both this file
and the .edn are `.chezmoiignore`d, so neither reaches `$HOME`.

## Why not just `brew install`

The karabiner goku is `yqrashawn/goku/goku`, a third-party tap, and brew will
not load an untrusted tap's formula without `brew trust`, which lets that tap's
code run unprompted.  Worse, plain `brew install goku` silently installs
something else entirely -- brew core has an unrelated `goku`, an HTTP load
tester.  And goku writes `~/.config/karabiner/karabiner.json` with no flag to
redirect it, so a stray run clobbers the live config.

So: the pinned release binary, run under a sandbox, with `$HOME` pointed
somewhere harmless.

## Setup

Work in a scratch directory.  `$W` below is that directory.

```sh
mkdir -p "$W"/goku_dl && cd "$W"
curl -sL -o goku_dl/goku-arm.zip \
  https://github.com/yqrashawn/GokuRakuJoudo/releases/download/v0.8.0/goku-arm.zip
shasum -a 256 goku_dl/goku-arm.zip
# must equal the sha the formula pins:
# c912f151f01067eac4effe36c278e5b3a5274febdbfdbe58de5556ba36461008
unzip -q goku_dl/goku-arm.zip -d goku_bin      # -> goku_bin/goku/{goku,gokuw}
```

v0.8.0 is both the pinned and the latest release (Feb 2025).  The bundle is
ad-hoc signed and `codesign -v` fails on it after unzipping, which is expected
for a self-built GraalVM binary and another reason to keep it jailed.

goku shells out to `joker` to lint the EDN -- literally
`$SHELL -i -c "joker --lint <path>"`, an interactive shell, which is why the
run below sets `SHELL` and why `env -i` alone makes it die with
`Cannot run program ""`.  joker is in brew **core**, so it needs no tap:

```sh
brew install joker        # left installed between runs, see Cleaning up
```

## The sandbox

Deny-default does not work: on macOS 26 a profile with `(deny file-read*)`
kills the process before `main`, with SIGABRT, no stderr and nothing in the
log, and no allow-list of `/usr/lib`, `/System`, `/bin`, the dyld cache or the
Preboot cryptexes rescues it.  Deny-by-exception does work, and covers what
actually matters.  Write this as `$W/jail.sb`, with the two paths spelled out
in full -- `$HOME` must be the real one, `$W` your scratch directory:

```scheme
(version 1)
(allow default)

;; no talking to anything
(deny network*)

;; read nothing of the real home -- secrets, keys, the live config
(deny file-read* (subpath "/Users/YOU"))

;; write nowhere but the jail
(deny file-write*)
(allow file-write*
       (subpath "/path/to/W/jail")
       (literal "/dev/null") (literal "/dev/stdout") (literal "/dev/stderr"))
```

Verified boundaries, each probed rather than assumed: reads of `$HOME` and of
the live `karabiner.json` fail with `Operation not permitted`; writes outside
`jail/` fail the same way; HTTPS by hostname fails to resolve, and straight to
`1.1.1.1`, bypassing DNS, returns `http=000` where unsandboxed it is `301`.
Reads of `/usr`, `/System` and `/private/tmp` stay open -- this is "nothing of
yours, no network, no writes outside the jail", not a true capability box.
`sandbox-exec` is formally deprecated by Apple; Homebrew still relies on it.

## Running it

```sh
cd "$W"
mkdir -p jail/home/.config/karabiner
cp /path/to/chezmoi/private_dot_config/private_karabiner/karabiner.edn \
   jail/home/.config/karabiner.edn          # note: NOT inside karabiner/
cp /path/to/chezmoi/private_dot_config/private_karabiner/karabiner.base.json \
   now.json
cp now.json jail/home/.config/karabiner/karabiner.json   # goku READS this
```

Compare against the base, not the live `~/.config/karabiner/karabiner.json`:
on a machine with a `karabiner.local.json` the live file carries that
machine's additions too, and they are not in the edn.

That last copy is not optional, and the dry run is why it is easy to miss. Even
with `-d`, goku's `update-to-karabiner-json` opens
`$HOME/.config/karabiner/karabiner.json` before printing anything, so without a
copy inside the jail it dies with a java `FileNotFoundException` and an empty
stdout. The two copies are the same bytes; `now.json` is the one the comparison
reads, this one only feeds goku.

```sh
env -i HOME="$PWD/jail/home" PATH=/opt/homebrew/bin:/usr/bin:/bin \
       TERM=dumb SHELL=/bin/zsh \
  sandbox-exec -f jail.sb "$PWD/goku_bin/goku/goku" -d > out.json 2> out.err
```

`-d` is a dry run: it prints the compiled config to stdout and writes nothing.
Without it goku rewrites `$HOME/.config/karabiner/karabiner.json`, which inside
the jail is the throwaway copy -- the sandbox is the guarantee, the `HOME`
redirection only the convenience.  `goku -h` reports the paths it resolved, so
run that first if anything looks wrong.

**It exits 1 even when it worked.** Judge the run by `out.err` being empty and
`out.json` holding a complete config, not by the status.

Note goku's input path is `~/.config/karabiner.edn`, a level **above** the
`karabiner/` directory the file lives in here.

## Comparing

Three outcomes, and only the third is a problem:

- **identical** -- byte for byte.
- **equivalent** -- differs only in a way karabiner cannot observe.  Three
  known kinds: goku emits one `frontmost_application_unless` per
  `:applications` entry where the json merges the bundle ids into a single
  condition (karabiner ANDs conditions, so `unless(A or B)` is
  `unless(A) and unless(B)`); it orders a `to` event's `modifiers` list
  differently, and that list is a set; and it hoists `parameters` from the
  manipulator to the rule-set level.
- **different** -- a real behaviour change.

```sh
python3 - <<'PY'
import json
g=json.load(open('out.json'))['complex_modifications']['rules']
c=json.load(open('now.json'))['profiles'][0]['complex_modifications']['rules']
def k(m):
    d=json.loads(json.dumps(m)); x=d.pop('conditions',None)
    d.pop('parameters',None)
    if x: d['_c']=sorted((y['type'],b) for y in x for b in y['bundle_identifiers'])
    for t in d.get('to',[]):
        if 'modifiers' in t: t['modifiers']=sorted(t['modifiers'])
    return json.dumps(d,sort_keys=True)
gm=sum(len(r['manipulators']) for r in g)
cm=sum(len(r['manipulators']) for r in c)
print(f"rules: goku {len(g)} live {len(c)}; manipulators: goku {gm} live {cm}")
if len(g)!=len(c) or gm!=cm: print("COUNTS DIFFER -- rest covers the overlap")
e=q=bad=0
for n,(G,C) in enumerate(zip(g,c)):
    for a,b in zip(G['manipulators'],C['manipulators']):
        if a==b: e+=1
        elif k(a)==k(b): q+=1
        else:
            bad+=1
            print(f"DIFFERS rule {n}:\n  goku", json.dumps(a),
                  "\n  live", json.dumps(b))
print(f"identical {e}, equivalent {q}, different {bad}")
PY
```

Print the counts and compare them, rather than reading the three totals alone.
`zip` stops at the shorter side, so a rule present on one side and not the
other is dropped silently and the run still reports `different 0` -- the one
failure this check exists to catch, reported as a pass.  The totals above are
what the counts should be; a rule added since will move them.

**Expected as of 2026-11-27: identical 35, equivalent 9, different 0**, over 16
rules and 44 manipulators -- the counts both sides reported in that run.  Each
earlier record, for reading a count that has fallen behind: 33/9/0 over 15
rules and 42 manipulators before the screenshot rule, 31/9/0 over 14 rules and
40 manipulators before the window-cycling rule, 29/9/0 over 38 manipulators
before the chrome and chatgpt launchers, and 27/9/0 over 13 rules and 36
manipulators before the two vscode rules.  Note the launchers landed as
*identical*, not equivalent: a shell command has no conditions to group.  So
did the two rules each of the last two runs was for -- the only evidence that
goku accepts `:f19` rather than dropping it, and that a key event and a shell
command in one to vector reach the json as the two-element `to` array they are
meant to be, `$HOME` in the command untouched.

If a run reports a difference in the tab-switching rule, look at `:tabapps`
first. It exists because an `if` condition cannot be split: goku emits one
`frontmost_application_if` per `:applications` keyword and karabiner ANDs
conditions, so `[:terminals :vscode]` would compile to a rule that can never
fire. The `:!emacs :!terminals` vectors elsewhere are safe only because
`unless(A) and unless(B)` is exactly `unless(A or B)`.

Anything reported as different is real drift -- either the .edn was not updated
alongside the .json, or a translation is wrong.

## Things goku does silently

One rule explains nearly all of it: **goku's name for a thing is never
karabiner's name for it**, and a key it does not recognise is dropped without a
word.  So a wrong spelling does not fail, it produces a rule that quietly does
nothing.  Each of these was found by compiling and diffing, never by reading:

- `{:key :h :modi {...}}`, not karabiner's `:key_code` and `:modifiers`.  Given
  the karabiner spelling goku emits `"from": {}` -- a rule matching nothing.
- `{:softf {:sleep {}}}`, not `{:software_function
  {:iokit_power_management_sleep_system {}}}`.  goku renames `:sleep` on the
  way out, as it renames `:dbc` to `cg_event_double_click`.  Given the long
  form it emits `"to": [{}]`, an empty action.
- `S` is `left_shift`, and there is no letter at all for karabiner's plain
  `shift`, which matches *either* key.  So `:!CSh` narrows a binding rather
  than translating it, and the shifted bindings use the long form instead.
  This one is not a naming slip but a gap in the shorthand.

`src/karabiner_configurator/tos.clj` upstream is the list of to-side keys goku
accepts, and `froms.clj` the from-side.  Worth opening before inventing a
spelling: its header comments map each short name to the karabiner JSON it
produces.

Treat a clean compile as evidence of very little.  The comparison is the test.

## Cleaning up

```sh
rm -rf "$W"/goku_dl "$W"/goku_bin "$W"/jail
```

joker stays installed.  It is 19M from brew core, nothing else uses it --
`brew uses --installed joker` is empty -- and every run of this check wants
it; `brew uninstall joker` if that stops being a fair trade.

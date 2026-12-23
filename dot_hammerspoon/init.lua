-- Hammerspoon config, applied by chezmoi from dot_hammerspoon/init.lua.
--
-- What it is for: cmd + ` goes to the frontmost app's previous window, the
-- one used before this one, rather than macOS's fixed cycle through all of
-- them; cmd + shift + ` opens a picker of that app's windows, most recently
-- used first, filtered by title as you type.
--
-- The keys arrive as cmd+F19 and cmd+shift+F19. karabiner turns the
-- physical cmd + ` into those, because macOS's own matching of ` dies in a
-- russian layout; its rule says why. macOS's "Move focus to next window",
-- symbolic hotkey 27, used to sit on cmd+F19 and is switched off by
-- bootstrap_mac.sh, since the system takes its own hotkeys first. So with
-- Hammerspoon not running, cmd + ` does nothing at all.
--
-- Needs the Accessibility grant: System Settings -> Privacy & Security ->
-- Accessibility -> Hammerspoon. Without it windows can be neither read nor
-- focused, and both keys quietly do nothing.

require("hs.ipc")       -- the `hs` command line tool talks to this
hs.autoLaunch(true)     -- start at login; this is the setting's only home

local log = hs.logger.new("winswitch", "info")

-- Reload by itself when chezmoi apply rewrites a .lua file here.
configWatcher = hs.pathwatcher.new(hs.configdir, function(paths)
  for _, p in ipairs(paths) do
    if p:match("%.lua$") then hs.reload() return end
  end
end):start()

---------------------------------------------------------------------------
-- Recency
--
-- Kept by hand rather than read from hs.window.orderedWindows(), which is
-- stacking order on the current Space only: a window on another Space, or a
-- full-screen one, which is a Space of its own, is not in it. Nor through
-- hs.window.filter, whose all-apps filter observes every window of every
-- app and is known to be slow. One AX observer is enough: on the frontmost
-- app, moved along as apps activate, for its focused-window changes. A
-- window once seen stays reachable on any Space through its stored handle.
---------------------------------------------------------------------------

local MRU_MAX = 200
local mru = {}   -- {win = hs.window, id = number, pid = number}, newest first

local function touch(win)
  if not win then return end
  local id = win:id()
  if not id then return end
  for i, e in ipairs(mru) do
    if e.id == id then table.remove(mru, i) break end
  end
  local app = win:application()
  if not app then return end
  table.insert(mru, 1, {win = win, id = id, pid = app:pid()})
  if #mru > MRU_MAX then table.remove(mru) end
end

local focusWatcher
local function watchApp(app)
  if focusWatcher then focusWatcher:stop() focusWatcher = nil end
  if not app then return end
  touch(app:focusedWindow())
  focusWatcher = app:newWatcher(function() touch(app:focusedWindow()) end)
  focusWatcher:start({hs.uielement.watcher.focusedWindowChanged})
end

appWatcher = hs.application.watcher.new(function(_, event, app)
  if event == hs.application.watcher.activated then watchApp(app) end
end):start()

-- Seed from stacking order, back to front, so the frontmost ends up first.
do
  local ordered = hs.window.orderedWindows()
  for i = #ordered, 1, -1 do touch(ordered[i]) end
  watchApp(hs.application.frontmostApplication())
end

-- Standard windows only: AXStandardWindow, so no dialogs, sheets, panels or
-- popups, which is also the check that drops a window since closed. Cursor's
-- windows, one per folder, are all standard ones; settings and the like are
-- tabs inside them. A minimized window counts too, though it does not pass:
-- macOS reports one as AXDialog for as long as it stays in the Dock.
local function counts(w)
  return w:isStandard() or w:isMinimized()
end

-- The frontmost app's windows, most recently used first: those seen
-- focused, then any never seen, in the app's own order.
local function appWindows(app)
  local pid, seen, out = app:pid(), {}, {}
  for _, e in ipairs(mru) do
    if e.pid == pid and not seen[e.id] and counts(e.win) then
      seen[e.id] = true
      out[#out + 1] = e.win
    end
  end
  for _, w in ipairs(app:allWindows()) do
    local id = w:id()
    if id and not seen[id] and counts(w) then
      seen[id] = true
      out[#out + 1] = w
    end
  end
  return out
end

local function focus(win)
  if win:isMinimized() then win:unminimize() end
  win:focus()
  win:raise()
  touch(win)
end

-- The frontmost app and its windows, the focused one recorded first: the
-- watcher moves to an app only once it is active, so a window clicked
-- straight from another app can reach focus before anything sees it.
local function current()
  local app = hs.application.frontmostApplication()
  if not app then return end
  local cur = app:focusedWindow()
  touch(cur)
  return app, cur, appWindows(app)
end

---------------------------------------------------------------------------
-- cmd + `: the previous window
--
-- Pressed again, it comes back: the two most recent windows trade places,
-- which is the point. Minimized windows are skipped, as macOS's own cycle
-- skips them -- one minimized on purpose is out of the way, not next in
-- line; the picker still has them. With no other window, nothing happens,
-- silently.
---------------------------------------------------------------------------

local function previous()
  local app, cur, wins = current()
  if not app then return end
  local curId = cur and cur:id()
  for _, w in ipairs(wins) do
    if w:id() ~= curId and not w:isMinimized() then
      log.d("previous:", w:title())
      focus(w)
      return
    end
  end
end
hs.hotkey.bind({"cmd"}, "f19", previous)

---------------------------------------------------------------------------
-- cmd + shift + `: the picker
--
-- The previous window is the first row, so Enter at once does what cmd + `
-- does; the current one is last, marked, rather than left out, so that the
-- list never comes up empty. Typing filters on the title, where Cursor puts
-- the folder name. The same key again, or Esc, closes it.
---------------------------------------------------------------------------

local pickerWins = {}

local picker = hs.chooser.new(function(choice)
  if not choice then return end
  local w = pickerWins[choice.id]
  pickerWins = {}
  if w then focus(w) end
end)
picker:rows(8)

local function pick()
  if picker:isVisible() then picker:hide() return end
  local app, cur, wins = current()
  if not app then return end
  local curId = cur and cur:id()
  local choices, last = {}, nil
  pickerWins = {}
  for _, w in ipairs(wins) do
    local id = w:id()
    pickerWins[id] = w
    local title = w:title()
    if title == "" then title = "(untitled)" end
    local row = {text = title, id = id}
    if id == curId then
      row.subText = "current"
      last = row
    else
      if w:isMinimized() then row.subText = "minimized" end
      choices[#choices + 1] = row
    end
  end
  if last then choices[#choices + 1] = last end
  picker:placeholderText(app:name())
  picker:choices(choices)
  picker:query("")      -- the chooser keeps the last search text otherwise
  picker:show()
end
hs.hotkey.bind({"cmd", "shift"}, "f19", pick)

-- For poking at it from the `hs` command line:
-- hs -c 'winswitch.log.setLogLevel("debug")', hs -c 'winswitch.previous()'.
winswitch = {previous = previous, pick = pick, picker = picker, mru = mru,
             log = log}

log.i("loaded")

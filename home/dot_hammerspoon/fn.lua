-- System Settings > Keyboard > Press Globe/Fn key to: Do Nothing.
-- Dictation shortcut in Keyboard settings: Control-Option-Command-D.
-- Tap Fn for Emoji & Symbols; hold it for 0.45 seconds to start Dictation.
-- Holding starts Dictation; releasing Fn does not stop it.
local M = { holdSeconds = 0.45 }
local types = hs.eventtap.event.types
local sourceTag = 0x464E4745
local sourceProperty = hs.eventtap.event.properties.eventSourceUserData
local down, used, held = false, false, false
local holdTimer

local function stopTimer()
  if holdTimer then
    holdTimer:stop()
    holdTimer = nil
  end
end

local function shortcut(modifiers, key)
  -- Tag our events so the watcher does not mistake them for an Fn chord.
  for _, isDown in ipairs({ true, false }) do
    hs.eventtap.event.newKeyEvent(modifiers, key, isDown)
      :setProperty(sourceProperty, sourceTag):post()
  end
end

local function hasOtherModifier(flags)
  return flags.cmd or flags.ctrl or flags.alt or flags.shift
end

M.watcher = hs.eventtap.new({
  types.flagsChanged, types.keyDown,
  types.leftMouseDown, types.rightMouseDown, types.otherMouseDown,
  types.scrollWheel,
}, function(event)
  if event:getProperty(sourceProperty) == sourceTag then return false end

  local eventType = event:getType()
  -- Check the physical Fn keycode as arrow/function keys can also carry fn.
  if eventType == types.flagsChanged and event:getKeyCode() == 63 then
    local flags = event:getFlags()
    local pressed = flags.fn == true
    if pressed and not down then
      down, used, held = true, not not hasOtherModifier(flags), false
      stopTimer()
      if not used then
        holdTimer = hs.timer.doAfter(M.holdSeconds, function()
          holdTimer = nil
          if down and not used then
            held = true
            shortcut({ "ctrl", "alt", "cmd" }, "d")
          end
        end)
      end
    elseif not pressed and down then
      stopTimer()
      local tapped = not used and not held
      down = false
      if tapped then shortcut({ "ctrl", "cmd" }, "space") end
    end
  elseif down then
    -- Leave Fn+key, modifier, and mouse gestures to macOS and other bindings.
    used = true
    stopTimer()
  end
  return false
end):start()

-- Recover cleanly if the computer sleeps while Fn is held.
M.sleepWatcher = hs.caffeinate.watcher.new(function(event)
  if event == hs.caffeinate.watcher.systemWillSleep then
    stopTimer()
    down, used, held = false, false, false
  end
end):start()

return M

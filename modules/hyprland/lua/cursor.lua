cursor = {}

-- The monitor focus landed on, if the cursor isn't already there.
local function moved_monitor()
  local monitor = hl.get_active_monitor()

  if not monitor then
    return nil
  end

  local at_cursor = hl.get_monitor_at_cursor()

  if at_cursor and at_cursor.id == monitor.id then
    return nil
  end

  return monitor
end

local function to_corner()
  hl.dispatch(hl.dsp.cursor.move_to_corner({ corner = 2 }))
end

local function to_center(monitor)
  hl.dispatch(hl.dsp.cursor.move({
    x = monitor.x + monitor.width / 2,
    y = monitor.y + monitor.height / 2,
  }))
end

-- no_warps keeps the cursor put, and move_to_corner has no window to aim at on
-- an empty workspace, so aim at the monitor instead.
function cursor.follow_focus()
  if hl.get_active_window() then
    to_corner()
    return
  end

  local monitor = moved_monitor()

  if monitor then
    to_center(monitor)
  end
end

-- Workspace switches only warp when they land on another monitor.
function cursor.follow_monitor()
  local monitor = moved_monitor()

  if not monitor then
    return
  end

  if hl.get_active_window() then
    to_corner()
  else
    to_center(monitor)
  end
end

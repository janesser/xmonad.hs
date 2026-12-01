-- Keep only your personal keybinding overrides here. Add new bindings or
-- unbind defaults before replacing them.

-- See current bindings and descriptions:
--   omarchy menu keybindings --print

-- To disable every Omarchy default binding, set this in
-- ~/.config/hypr/hyprland.lua before require("default.hypr.omarchy"), then add
-- only the bindings you want below:
--   omarchy_default_bindings = false

-- To disable all preinstalled app/webapp bindings, set:
--   omarchy_preinstalled_bindings = false

-- Add a new binding.
-- o.bind("SUPER + SHIFT + R", "SSH", "alacritty -e ssh your-server")

-- Change an existing binding by unbinding it first, then binding the key again.
-- This example changes SUPER+SPACE from the launcher to the Omarchy root menu.
-- hl.unbind("SUPER + SPACE")
-- o.bind("SUPER + SPACE", "Omarchy menu", "omarchy-menu toggle root")

-- Disable a default binding without replacing it.
-- hl.unbind("SUPER + SHIFT + B")

-- Logitech MX Keys examples:
-- o.bind("SUPER + SHIFT + S", nil, "omarchy-capture-screenshot")
-- o.bind("SUPER + H", nil, "voxtype record toggle")
-- o.bind("SUPER + PERIOD", nil, "omarchy-shell shell toggle omarchy.emojis")

------------------------------------------------------------------------------------------

local paths = require("default.hypr.paths")

-- https://github.com/omacom/omarchy/blob/quattro/default/hypr/bindings/tiling.lua

require(paths.omarchy_path .. "/default/hypr/bindings/tiling")

hl.unbind("SUPER + TAB")
o.bind("SUPER + TAB", "Cycle windows in workspace", hl.dsp.window.cycle_next())
hl.unbind("SUPER + SHIFT + TAB")
o.bind("SUPER + SHIFT + TAB", "Cycle windows in workspace", hl.dsp.window.cycle_next({ next = false }))

-- https://github.com/omacom/omarchy/blob/quattro/default/hypr/bindings/media.lua

require(paths.omarchy_path .. "/default/hypr/bindings/media")

o.bind("SUPER + CTRL + UP", "Move up", hl.dsp.window.swap({direction = "up"}))
o.bind("SUPER + CTRL + DOWN", "Move down", hl.dsp.window.swap({direction = "down"}))
o.bind("SUPER + CTRL + LEFT", "Move left", hl.dsp.window.swap({direction = "left"}))
o.bind("SUPER + CTRL + RIGHT", "Move right", hl.dsp.window.swap({direction = "right"}))
o.bind("SUPER + SPACE", "Cycle workspace layout", "omarchy-hyprland-workspace-layout-toggle")
o.bind("SUPER + SHIFT + C", "Close window", hl.dsp.window.close())

-- https://github.com/omacom/omarchy/blob/quattro/default/hypr/bindings/utilities.lua

hl.unbind("SUPER + P")
o.bind("SUPER + P", "Dynamic menu", "~/.config/omarchy/plugins/jesusarchive.dynamic-menu/bin/dmenu_run")
o.bind("SUPER + SHIFT + P", "Omarchy menu", "omarchy-menu toggle root")
o.bind("SUPER + SHIFT + Q", "System", "omarchy-menu toggle system" )

o.bind_toggle("SUPER + SHIFT + T", "Toggle locking on idle", "idle" )

o.bind("SUPER + SHIFT + COMMA", "Config (omarchy)", "code.omarchy")
o.bind("SUPER + SHIFT + PERIOD", "Config (chezmoi)", "code.chezmoi")

o.bind("SUPER + SHIFT + H", "Keybindings", "omarchy-menu-keybindings")
o.bind("SUPER + SHIFT + CTRL + H", "Keybindings (herdr)", "omarchy-menu-herdr-keybindings")

o.bind("SUPER + SHIFT + L", "Lock system", "omarchy-system-lock")

o.bind("PRINT", "Screenshot", "omarchy-capture-screenshot")

-- https://wiki.archlinux.de/title/XKB#Umlaute_(normale_Definition)
o.bind("CTRL + odiaeresis", "Clipboard manager", "omarchy-shell shell toggle omarchy.clipboard")

-- https://github.com/omacom/omarchy/blob/quattro/default/hypr/bindings/applications.lua

hl.unbind("SUPER + SHIFT + RETURN")
o.bind("SUPER + SHIFT + RETURN", "Terminal", "foot")
o.bind("SUPER + SHIFT + CTRL + RETURN", "Terminal (herdr)", "launch-herdr.sh")

o.bind("SUPER + E", "File manager", "pcmanfm")
o.bind("SUPER + SHIFT + W", "Browser", "librewolf")

-- documentation says "CTRL + SHIFT + ]"
o.bind("SUPER + SHIFT + F", "float/unfloat video", hl.dsp.send_shortcut({ mods = "CTRL + SHIFT", key = "9" }))

o.bind("SUPER + CTRL + T", "Toggle TODO", "omarchy-shell shell toggle todo.plugin")

-- https://github.com/omacom/omarchy/blob/quattro/default/hypr/bindings/dictation.lua

require(paths.omarchy_path .. "/default/hypr/bindings/dictation")

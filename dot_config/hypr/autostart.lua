-- Extra autostart processes.
-- o.launch_on_start("my-service")

o.launch_on_start("foot.btop")
o.launch_on_start("nextcloud")
o.launch_on_start("pwvucontrol")

o.launch_on_start("rencal")
o.launch_on_start("hylki")
o.launch_on_start("signal-desktop")
o.launch_on_start("zapfast")

-- https://wiki.hypr.land/configuring/core/rules/window-rules/

-- $ hyprctl clients

hl.window_rule({ match = { class = "signal" }, workspace = "2 silent" })
hl.window_rule({ match = { class = "co.hyprlab.Hylki" }, workspace = "2 silent" })
hl.window_rule({ match = { class = "rencal" }, workspace = "2 silent" })
hl.window_rule({ match = { class = "io.github.mrvladus.List" }, workspace = "2 silent" })
hl.window_rule({ match = { class = "zapfast" }, workspace = "2 silent" })

hl.window_rule({ match = { class = "zen" }, workspace = 3 })
hl.window_rule({ match = { class = "librewolf", float = false }, workspace = 3 })

hl.window_rule({ match = { class = "com.saivert.pwvucontrol" }, workspace = "9 silent" })

hl.window_rule({ match = { class = "org.keepassxc.KeePassXC" }, workspace = "8 silent" })

hl.window_rule({
    match = { initial_title = "Bild-im-Bild" },
    float = true,
    pin = true,
    size = { 400, 300 },
    move = { "monitor_w - 402", "30" }
})

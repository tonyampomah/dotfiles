--#################
--### AUTOSTART ###
--#################

hl.on("hyprland.start", function()
    hl.exec_cmd("~/.config/hypr/clamshell.sh check")

    -- Start graphical session
    hl.exec_cmd("systemctl --user start graphical-session.target")

    -- Polkit authentication agent
    hl.exec_cmd("systemctl --user start hyprpolkitagent")

    -- Desktop services
    hl.exec_cmd("hyprpaper")
    hl.exec_cmd("hyprsunset")
    hl.exec_cmd("waybar")
    hl.exec_cmd("swaync")
    hl.exec_cmd("mpd")
    hl.exec_cmd("emacs")

    -- Applications on specific workspaces
    hl.exec_cmd("hyprctl dispatch exec '[workspace 10 silent] nextcloud'")
    hl.exec_cmd("hyprctl dispatch exec '[workspace 2 silent] emacs'")

end)

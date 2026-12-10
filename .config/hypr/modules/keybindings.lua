--#############################################################################
--#                                 KEYBINDINGS                                #
--#############################################################################
local mainMod = "ALT"
local terminal = "kitty"
local fileManager = "nautilus"
local menu = "fuzzel"

-- Helper for application shortcuts
local function app(key, command, modifiers)
    hl.bind(modifiers .. " + " .. key, hl.dsp.exec_cmd(command))
end

--#############################################################################
--#                              MOD BINDINGS                                  #
--#############################################################################

-- Applications
app("Return", terminal, mainMod)
app("R", "hyprctl reload", mainMod)
app("Space", menu, mainMod)
app("I", "~/.config/rofi/bin/pass", mainMod)
app("B", "~/.config/fuzzel/bin/bookmark", mainMod)

-- Window management
hl.bind(mainMod .. " + Q", hl.dsp.window.close())
hl.bind(mainMod .. " + F", hl.dsp.window.fullscreen())
hl.bind(mainMod .. " + Tab", hl.dsp.focus({ workspace = "previous" }))

-- Toggle gaps off
app("G", "hyprctl keyword general:gaps_in 0 && hyprctl keyword general:gaps_out 0", mainMod)

-- Move focus with arrow keys
hl.bind(mainMod .. " + Left",  hl.dsp.focus({ direction = "left" }))
hl.bind(mainMod .. " + Right", hl.dsp.focus({ direction = "right" }))
hl.bind(mainMod .. " + Up",    hl.dsp.focus({ direction = "up" }))
hl.bind(mainMod .. " + Down",  hl.dsp.focus({ direction = "down" }))

-- Move focus with Vim keys
hl.bind(mainMod .. " + H", hl.dsp.focus({ direction = "left" }))
hl.bind(mainMod .. " + L", hl.dsp.focus({ direction = "right" }))
hl.bind(mainMod .. " + K", hl.dsp.focus({ direction = "up" }))
hl.bind(mainMod .. " + J", hl.dsp.focus({ direction = "down" }))


--#############################################################################
--#                             WORKSPACE SWITCHING                            #
--#############################################################################

for i = 1, 9 do
    hl.bind(mainMod .." + " .. i, hl.dsp.focus({ workspace = tostring(i) }))
end

hl.bind(mainMod .. " + 0", hl.dsp.focus({ workspace = "10" }))

-- Scroll through existing workspaces
hl.bind(mainMod .. " + mouse_down", hl.dsp.focus({ workspace = "e+1" }))
hl.bind(mainMod .. " + mouse_up",   hl.dsp.focus({ workspace = "e-1" }))


--#############################################################################
--#                           WINDOW MOVEMENT                                  #
--#############################################################################

-- Move windows with mouse
hl.bind(mainMod .. " + mouse:272", hl.dsp.window.drag(), { mouse = true })
hl.bind(mainMod .. " + mouse:273", hl.dsp.window.resize(), { mouse = true })


--#############################################################################
--#                          MOD + SHIFT BINDINGS                              #
--#############################################################################

-- Waybar controls
app("B", "pkill -SIGUSR1 waybar", "SUPER + SHIFT")
app("W", "pkill waybar && waybar &", "SUPER + SHIFT")

-- Restore gaps
app("G", "hyprctl keyword general:gaps_in 10 && hyprctl keyword general:gaps_out 20", "SUPER + SHIFT")

-- Window management
hl.bind(mainMod .. " + SHIFT + F", hl.dsp.window.float())
app("Return", fileManager, mainMod .. " + SHIFT")
app("E", "wlogout", mainMod .. " + SHIFT")

-- Screenshot
app("S", 'grim -g "$(slurp -d)" - | wl-copy', "SUPER + SHIFT")

-- Move windows to workspaces
for i = 1, 9 do
    hl.bind(
        mainMod .. " + SHIFT + " .. i,
        hl.dsp.window.move({ workspace = tostring(i) })
    )
end

hl.bind(mainMod .. " + SHIFT + 0", hl.dsp.window.move({ workspace = "10" }))

-- Move windows using Vim keys and arrows
local directions = {
    H = "left",
    Left = "left",
    L = "right",
    Right = "right",
    K = "up",
    Up = "up",
    J = "down",
    Down = "down",
}

for key, direction in pairs(directions) do
    hl.bind(
        mainMod .. " + SHIFT + " .. key,
        hl.dsp.window.move({ direction = direction })
    )
end


--#############################################################################
--#                         SUPER + CTRL BINDINGS                              #
--#############################################################################

app("Q", "hyprlock", "SUPER + CTRL")


--#############################################################################
--#                          MOD + CTRL BINDINGS                               #
--#############################################################################

-- Resize windows
local resize = {
    Left  = { x = -60, y = 0 },
    Right = { x = 60,  y = 0 },
    Up    = { x = 0,   y = -60 },
    Down  = { x = 0,   y = 60 },

    H = { x = -60, y = 0 },
    L = { x = 60,  y = 0 },
    K = { x = 0,   y = -60 },
    J = { x = 0,   y = 60 },
}

for key, amount in pairs(resize) do
    hl.bind(
        mainMod .. " + CTRL + " .. key,
        hl.dsp.window.resize({
            x = amount.x,
            y = amount.y,
            relative = true,
        })
    )
end


--#############################################################################
--#                         MOD + SUPER BINDINGS                               #
--#############################################################################

-- Theme switching
app("D", "gsettings set org.gnome.desktop.interface color-scheme 'prefer-dark'", mainMod .. " + SUPER")
app("L", "gsettings set org.gnome.desktop.interface color-scheme 'prefer-light'", mainMod .. " + SUPER")

-- Applications
local applications = {
    E = "emacs",
    Q = "qutebrowser",
    S = "slack",
    T = "teams",
    F = "firefox",
    G = "chromium-browser -no-default-browser-check",
    B = "brave-browser -no-default-browser-check",
    W = "wasistlos",
    Z = "zoom",
    I = "insomnia",
    C = "calibre",
}

for key, command in pairs(applications) do
    app(key, command, mainMod .. " + SUPER")
end


--#############################################################################
--#                         MULTIMEDIA BINDINGS                                #
--#############################################################################

-- Volume and brightness
local repeatingBindings = {
    XF86AudioRaiseVolume = "wpctl set-volume -l 1 @DEFAULT_AUDIO_SINK@ 5%+",
    XF86AudioLowerVolume = "wpctl set-volume @DEFAULT_AUDIO_SINK@ 5%-",
    XF86AudioMute = "wpctl set-mute @DEFAULT_AUDIO_SINK@ toggle",
    XF86AudioMicMute = "wpctl set-mute @DEFAULT_AUDIO_SOURCE@ toggle",
    XF86MonBrightnessUp = "brightnessctl s 10%+",
    XF86MonBrightnessDown = "brightnessctl s 10%-",
}

for key, command in pairs(repeatingBindings) do
    hl.bind(key, hl.dsp.exec_cmd(command), {
        repeating = true,
        locked = true,
    })
end

-- Fine brightness adjustment with mainMod
hl.bind(mainMod .. " + XF86MonBrightnessUp",
    hl.dsp.exec_cmd("brightnessctl s 1%+"),
    { repeating = true, locked = true }
)

hl.bind(mainMod .. " + XF86MonBrightnessDown",
    hl.dsp.exec_cmd("brightnessctl s 1%-"),
    { repeating = true, locked = true }
)

-- Media controls
local mediaBindings = {
    XF86AudioNext = "playerctl next",
    XF86AudioPause = "playerctl play-pause",
    XF86AudioPlay = "playerctl play-pause",
    XF86AudioPrev = "playerctl previous",
}

for key, command in pairs(mediaBindings) do
    hl.bind(key, hl.dsp.exec_cmd(command), {
        locked = true,
    })
end


--#############################################################################
--#                            MISC CONFIGURATION                              #
--#############################################################################

-- Clamshell mode
-- Lid opened:
-- hl.bind("switch:off:Lid Switch", hl.dsp.exec_cmd("~/.config/hypr/lid.sh open"))

-- Lid closed:
-- hl.bind("switch:on:Lid Switch", hl.dsp.exec_cmd("~/.config/hypr/lid.sh close"))

-- Focus through fullscreen windows
hl.config({
    binds = {
        movefocus_cycles_fullscreen = true,
    },
})


--#############################################################################
--#                              SCRATCHPADS                                   #
--#############################################################################


--###############################
--### SPECIAL WORKSPACE APPS ####
--###############################

local workspace_programs = {
    ["special:term"] = {
        "kitty",
        {
            float = true,
            size = "80% 70%",
            center = true,
        },
    },

    ["special:music"] = {
        "kitty -- ncmpcpp",
        {
            float = true,
            size = "80% 70%",
            center = true,
        },
    },

    ["special:volume"] = {
        "pavucontrol",
        {
            float = true,
            size = "80% 80%",
            center = true,
        },
    },
}

-- Automatically launch applications in empty special workspaces
hl.on("workspace.created", function(ws)
    if not ws.is_empty then
        return
    end

    local program = workspace_programs[ws.addressable_name]

    if not program then
        return
    end

    local cmd, rules = table.unpack(program)

    -- Copy window rules
    local launch_rules = {}

    for k, v in pairs(rules) do
        launch_rules[k] = v
    end

    -- Launch silently in the corresponding workspace
    launch_rules.workspace = ws.addressable_name .. " silent"

    hl.exec_cmd(cmd, launch_rules)
end)

-- Toggle scratchpads
hl.bind(mainMod .. " + T", hl.dsp.workspace.toggle_special("term"))
hl.bind(mainMod .. " + M", hl.dsp.workspace.toggle_special("music"))
hl.bind(mainMod .. " + SUPER + V", hl.dsp.workspace.toggle_special("volume"))
--#############################################################################
--#                     MACOS-STYLE COPY / PASTE SHORTCUTS                    #
--#############################################################################
hl.bind("SUPER + C", hl.dsp.send_shortcut({
    mods = "CTRL",
    key = "C"
}))

hl.bind("SUPER + X", hl.dsp.send_shortcut({
    mods = "CTRL",
    key = "X"
}))

hl.bind("SUPER + V", hl.dsp.send_shortcut({
    mods = "CTRL",
    key = "V"
}))

hl.bind("SUPER + A", hl.dsp.send_shortcut({
    mods = "CTRL",
    key = "A"
}))

hl.bind("SUPER + Z", hl.dsp.send_shortcut({
    mods = "CTRL",
    key = "Z"
}))

hl.bind("SUPER + SHIFT + Z", hl.dsp.send_shortcut({
    mods = "CTRL + SHIFT",
    key = "Z"
}))

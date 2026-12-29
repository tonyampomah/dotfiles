--################################
--### WINDOWS AND WORKSPACES #####
--################################

-- Helper for application workspace rules
local function app_workspace(class, workspace)
    hl.window_rule({
        match = {
            class = class,
        },
        workspace = tostring(workspace),
    })
end


--#############################
--### APPLICATION RULES #######
--#############################

-- Workspace 1: Browsers
app_workspace("org.mozilla.firefox", 1)
app_workspace("google-chrome-canary", 1)
app_workspace("brave-browser", 1)
app_workspace("chromium-browser", 1)

-- Workspace 2: Development
app_workspace("emacs", 2)
app_workspace("code-oss", 2)

-- Workspace 3: Communication
app_workspace("teams", 3)
app_workspace("wasistlos", 3)
app_workspace("com.rtosta.zapzap", 3)
app_workspace("slack", 3)
app_workspace("Slack", 3)

-- Workspace 4: Database
app_workspace("dbeaver", 4)

-- Workspace 5: API development
app_workspace("insomnia", 6)

-- Workspace 6: Productivity
app_workspace("calibre-gui", 6)
app_workspace("libreoffice-writer", 6)
app_workspace("libreoffice-calc", 6)
app_workspace("libreoffice-base", 6)
app_workspace("libreoffice-draw", 6)
app_workspace("libreoffice-impress", 6)
app_workspace("libreoffice-startcenter", 6)
app_workspace("libreoffice-math", 6)

-- Workspace 7: Email
app_workspace("net.thunderbird.Thunderbird", 7)

-- Workspace 8: DJ
app_workspace("VirtualBox Manager", 8)
app_workspace("VirtualBox Machine", 8)
app_workspace("Mixxx", 8)

-- Workspace 9: Music
app_workspace("org.gnome.Rhythmbox3", 9)

-- Workspace 10: Gaming
app_workspace("Steam", 10)

--#############################
--### OPTIONAL OPACITY ########
--#############################

-- Uncomment if required
-- hl.window_rule({
--     match = { class = "emacs" },
--     opacity = 0.9,
-- })

-- hl.window_rule({
--     match = { class = "kitty" },
--     opacity = 0.9,
-- })


--#############################
--### WORKSPACE CONFIGURATION ##
--#############################
-- Workspace 1: Default scrolling layout
hl.workspace_rule({
    workspace = "1",
    default = true,
    layout = "scrolling",
})

-- Workspace 2: Dwindle
hl.workspace_rule({
    workspace = "2",
    layout = "dwindle",
})

-- Workspace 3: Dwindle
hl.workspace_rule({
    workspace = "3",
    layout = "dwindle",
})

-- Workspace 7: Scrolling
hl.workspace_rule({
    workspace = "7",
    layout = "scrolling",
})

-- Workspace 9: Monocle
hl.workspace_rule({
    workspace = "9",
    layout = "monocle",
})

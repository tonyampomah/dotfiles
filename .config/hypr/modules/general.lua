--########################
--### GENERAL SETTINGS ###
--########################

hl.config({

    general = {
        gaps_in = 10,
        gaps_out = 20,

        border_size = 2,

        ["col.inactive_border"] = "rgba(595959aa)",

        resize_on_border = false,
        allow_tearing = false,

        layout = "scrolling",
    },

    -- Dwindle layout
    dwindle = {
        force_split = 2,
        preserve_split = true,
        smart_split = false,
        special_scale_factor = 0.8,
        smart_resizing = false,
    },

    -- Master layout
    master = {
        allow_small_split = false,
        special_scale_factor = 0.8,

        mfact = 0.5,

        new_status = "master",
        new_on_top = false,
        new_on_active = "none",

        smart_resizing = false,
        drop_at_cursor = true,
    },

    -- Scrolling layout
    scrolling = {
        fullscreen_on_one_column = true,
    },

    -- Decoration
    decoration = {
        rounding = 5,

        active_opacity = 1.0,
        inactive_opacity = 1.0,

        blur = {
            enabled = true,
            size = 8,
            passes = 1,
            vibrancy = 0.1696,
        },
    },

    -- Miscellaneous
    misc = {
        disable_hyprland_logo = true,
        force_default_wallpaper = 0,
    },

    -- XWayland
    xwayland = {
        force_zero_scaling = true,
    },

})


--########################
--### ANIMATION CURVES ###
--########################

hl.curve("easeOutQuint", {
    type = "bezier",
    points = {
        { 0.23, 1 },
        { 0.32, 1 },
    },
})

hl.curve("easeInOutCubic", {
    type = "bezier",
    points = {
        { 0.65, 0.05 },
        { 0.36, 1 },
    },
})

hl.curve("linear", {
    type = "bezier",
    points = {
        { 0, 0 },
        { 1, 1 },
    },
})

hl.curve("almostLinear", {
    type = "bezier",
    points = {
        { 0.5, 0.5 },
        { 0.75, 1.0 },
    },
})

hl.curve("quick", {
    type = "bezier",
    points = {
        { 0.15, 0 },
        { 0.1, 1 },
    },
})


--########################
--### ANIMATIONS #########
--########################

-- Enable global animations
-- hl.animation({
--     leaf = "global",
--     enabled = true,
--     speed = 10,
--     curve = "default",
-- })





hl.animation({
    leaf = "fadeIn",
    enabled = true,
    speed = 1.73,
    curve = "almostLinear",
})

hl.animation({
    leaf = "fadeOut",
    enabled = true,
    speed = 1.46,
    curve = "almostLinear",
})

hl.animation({
    leaf = "fade",
    enabled = true,
    speed = 3.03,
    curve = "quick",
})

hl.animation({
    leaf = "layers",
    enabled = true,
    speed = 3.81,
    curve = "easeOutQuint",
})

hl.animation({
    leaf = "layersIn",
    enabled = true,
    speed = 4,
    curve = "easeOutQuint",
    style = "fade",
})

hl.animation({
    leaf = "layersOut",
    enabled = true,
    speed = 1.5,
    curve = "linear",
    style = "fade",
})

hl.animation({
    leaf = "fadeLayersIn",
    enabled = true,
    speed = 1.79,
    curve = "almostLinear",
})

hl.animation({
    leaf = "fadeLayersOut",
    enabled = true,
    speed = 1.39,
    curve = "almostLinear",
})

hl.animation({
    leaf = "workspaces",
    enabled = true,
    speed = 1.94,
    curve = "almostLinear",
    style = "fade",
})

hl.animation({
    leaf = "workspacesIn",
    enabled = true,
    speed = 1.21,
    curve = "almostLinear",
    style = "fade",
})

hl.animation({
    leaf = "workspacesOut",
    enabled = true,
    speed = 1.94,
    curve = "almostLinear",
    style = "fade",
})

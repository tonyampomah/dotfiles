--########################
--### GENERAL SETTINGS ###
--########################
hl.config({
    general = {
        gaps_in = 10,
        gaps_out = 15,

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
        rounding = 20,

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

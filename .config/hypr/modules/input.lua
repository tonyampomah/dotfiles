--#############
--### INPUT ###
--#############
hl.config({
    input = {
        resolve_binds_by_sym = 1,
    },
})

-- Apple internal keyboard / trackpad
hl.device({
    name = "apple-internal-keyboard-/-trackpad",
    kb_layout = "gb",
    repeat_rate = 35,
    repeat_delay = 300,
    kb_options = "ctrl:nocaps",
})

-- Apple SPI keyboard
hl.device({
    name = "apple-spi-keyboard",
    kb_layout = "gb",
    kb_variant = "mac",
    repeat_rate = 60,
    repeat_delay = 250,
    kb_options = "ctrl:nocaps,altwin:swap_alt_win",
})

-- AT translated set 2 keyboard
hl.device({
    name = "at-translated-set-2-keyboard",
    kb_layout = "gb",
    repeat_rate = 80,
    repeat_delay = 300,
    kb_options = "ctrl:nocaps",
})

-- Keychron Link keyboard
hl.device({
    name = "keychron--keychron-link--keyboard",
    kb_layout = "gb",
    kb_variant = "mac",
    repeat_rate = 80,
    repeat_delay = 300,
    -- kb_options = "ctrl:nocaps",
    kb_options = "ctrl:nocaps,altwin:swap_alt_win",
})

-- Keychron K1 Max
hl.device({
    name = "keychron-k1-max-keyboard",
    kb_layout = "gb",
    kb_variant = "mac",
    repeat_rate = 80,
    repeat_delay = 300,
    kb_options = "ctrl:nocaps",
})

-- General input configuration
hl.config({
    input = {
        touchpad = {
            natural_scroll = true,
        },
    },
})

-- Epic Mouse
hl.device({
    name = "epic-mouse-v1",
    sensitivity = -0.5,
})

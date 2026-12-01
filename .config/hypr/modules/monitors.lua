--################
--### MONITORS ###
--################

-- External ultrawide monitor
-- hl.monitor({
--     name = "DP-1",
--     resolution = "3840x1600@75",
--     position = { x = 0, y = 0 },
--     scale = 1.25,
-- })

-- Internal laptop display
hl.monitor({
    output = "eDP-1",
    mode     = "preferred",
    -- resolution = "1920x1200@60",
    position = "auto",
    scale = "1.25",
})

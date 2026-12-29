--################
--### MONITORS ###
--################

-- External LG ultrawide (primary)
hl.monitor({
    output = "DP-1",
    mode = "3840x1600@75",
    position = "0x0",
    scale = 1.33,
})

-- Laptop display (right)
hl.monitor({
    output = "eDP-1",
    mode = "1920x1200@59.95",
    position = "3840x0",
    scale = 1.25,
})

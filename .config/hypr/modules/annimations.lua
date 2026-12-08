-- ==========================================
-- Hyprland Animations
-- ==========================================

-- Bezier curves
hl.curve("easeOutQuint", {
    type = "bezier",
    points = {
        { 0.23, 1.00 },
        { 0.32, 1.00 }
    }
})

hl.curve("easeInOutCubic", {
    type = "bezier",
    points = {
        { 0.65, 0.00 },
        { 0.35, 1.00 }
    }
})

hl.curve("quick", {
    type = "bezier",
    points = {
        { 0.15, 0.00 },
        { 0.10, 1.00 }
    }
})

hl.curve("linear", {
    type = "bezier",
    points = {
        { 0.00, 0.00 },
        { 1.00, 1.00 }
    }
})

-- Global
hl.animation({
    leaf = "global",
    enabled = true,
    speed = 5,
    bezier = "easeOutQuint"
})

-- Windows
hl.animation({
    leaf = "windows",
    enabled = true,
    speed = 4,
    bezier = "easeOutQuint",
    style = "popin"
})

hl.animation({
    leaf = "windowsIn",
    enabled = true,
    speed = 4,
    bezier = "easeOutQuint",
    style = "popin"
})

hl.animation({
    leaf = "windowsOut",
    enabled = true,
    speed = 3,
    bezier = "quick",
    style = "popin"
})

hl.animation({
    leaf = "windowsMove",
    enabled = true,
    speed = 4,
    bezier = "easeInOutCubic"
})

-- Fade
hl.animation({
    leaf = "fade",
    enabled = true,
    speed = 4,
    bezier = "linear"
})

-- Workspaces
hl.animation({
    leaf = "workspaces",
    enabled = true,
    speed = 5,
    bezier = "easeOutQuint",
    style = "slide"
})

-- Special workspaces
hl.animation({
    leaf = "specialWorkspace",
    enabled = true,
    speed = 5,
    bezier = "easeOutQuint",
    style = "slidevert"
})

-- Layers
hl.animation({
    leaf = "layers",
    enabled = true,
    speed = 4,
    bezier = "easeOutQuint",
    style = "fade"
})

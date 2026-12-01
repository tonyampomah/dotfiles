--################################
--### ENVIRONMENT VARIABLES ######
--################################

-- Wayland / Hyprland
hl.env("QT_QPA_PLATFORM", "wayland")
hl.env("QT_AUTO_SCREEN_SCALE_FACTOR", "1")
hl.env("QT_WAYLAND_DISABLE_WINDOWDECORATION", "1")

hl.env("GDK_BACKEND", "wayland")
hl.env("CLUTTER_BACKEND", "wayland")
hl.env("SDL_VIDEODRIVER", "wayland")

-- Firefox
hl.env("MOZ_ENABLE_WAYLAND", "1")
hl.env("MOZ_DRM_DEVICE", "/dev/dri/renderD128")

-- XDG session
hl.env("XDG_CURRENT_DESKTOP", "Hyprland")
hl.env("XDG_SESSION_TYPE", "wayland")
hl.env("XDG_SESSION_DESKTOP", "Hyprland")

-- Hyprcursor
hl.env("HYPRCURSOR_THEME", "rose-pine-hyprcursor")
hl.env("HYPRCURSOR_SIZE", "24")

-- Alternative cursor theme
-- hl.env("HYPRCURSOR_THEME", "Bibata-Modern-Ice")

-- Toolkit scaling
hl.env("GDK_SCALE", "1")
hl.env("XCURSOR_SIZE", "32")

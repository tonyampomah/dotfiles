#!/usr/bin/env bash

INTERNAL_DISPLAY="eDP-1"
EXTERNAL_DISPLAY="DP-1"

# --- FUNCTIONS ---

get_lid_state() {
    for lid in /proc/acpi/button/lid/*/state; do
        [[ -f "$lid" ]] || continue

        if grep -q "open" "$lid"; then
            echo "open"
        else
            echo "closed"
        fi

        return
    done

    echo "unknown"
}

# --- LOGIC ---

case "$1" in
    close)
        # Check whether external monitor is connected
        if hyprctl -j monitors all | jq -e \
            --arg monitor "$EXTERNAL_DISPLAY" \
            'any(.[]; .name == $monitor)' >/dev/null; then

            hyprctl eval \
                "hl.monitor({ output = \"$INTERNAL_DISPLAY\", disabled = true })" \
                >/dev/null 2>&1
        fi
        ;;

    open)
        # Restore internal display
        hyprctl eval \
            "hl.monitor({ output = \"$INTERNAL_DISPLAY\", disabled = false, mode = \"preferred\", position = \"auto\", scale = 1.25 })" \
            >/dev/null 2>&1
        ;;

    check)
        # Detect lid state and apply appropriate display configuration
        case "$(get_lid_state)" in
            open)
                "$0" open
                ;;
            closed)
                "$0" close
                ;;
            *)
                echo "Unable to determine laptop lid state."
                exit 1
                ;;
        esac
        ;;

    *)
        echo "Usage: $0 [open|close|check]"
        exit 1
        ;;
esac

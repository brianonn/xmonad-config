#!/usr/bin/env bash

# Kill any existing OSD instances so they don't stack up
pkill -f "dzen2.*OSD"

# 1. Capture the percentage passed from your brightness function (e.g. 85)
PCT=$1

# 2. Choose symbols based on brightness intensity
if [ "$PCT" -le 30 ]; then
    SYMBOL="    "  # Low brightness icon (Font Awesome / Nerd Font)
elif [ "$PCT" -le 70 ]; then
    SYMBOL="    "  # Medium brightness icon
else
    SYMBOL="    "  # High brightness icon
fi

# 3. Configure Geometric Layout (macOS look)
# Assuming a standard 1920x1080 screen. Adjust width/height to your preference.
OSD_WIDTH=260
OSD_HEIGHT=60
SCREEN_WIDTH=1920
SCREEN_HEIGHT=1080

# Calculate exact bottom-center positioning (e.g., 120px above the screen edge)
X_POS=$(( (SCREEN_WIDTH - OSD_WIDTH) / 2 ))
Y_POS=$(( SCREEN_HEIGHT - OSD_HEIGHT - 120 ))

# 4. Generate the Progress Bar Visual
# Creates a clean line of 15 blocks tracking the progress matching the macOS look
BAR_LENGTH=15
FILLED=$(( (PCT * BAR_LENGTH) / 100 ))
EMPTY=$(( BAR_LENGTH - FILLED ))

BAR_VISUAL=""
for ((i=0; i<FILLED; i++)); do BAR_VISUAL="${BAR_VISUAL}■"; done
for ((i=0; i<EMPTY; i++)); do BAR_VISUAL="${BAR_VISUAL}□"; done

# 5. Build the Text Payload
# dzen2 accepts formatting tags like ^fg() to color-code text dynamically
FONT="Inter:size=13:bold"
BG_COLOR="#1A1A1A"  # Dark translucent-looking macOS grey
FG_COLOR="#FFFFFF"  # White text/icons
MUTE_COLOR="#555555" # Dim grey for empty bar spaces

PAYLOAD="^fg($FG_COLOR)$SYMBOL ^fn($FONT)$BAR_VISUAL^fg()  ${PCT}%"

# 6. Pipe directly into dzen2 with an automatic 2-second expiration timeout
echo "$PAYLOAD" | dzen2 -p 2 \
                        -x "$X_POS" -y "$Y_POS" \
                        -w "$OSD_WIDTH" -h "$OSD_HEIGHT" \
                        -fn "$FONT" -bg "$BG_COLOR" -fg "$FG_COLOR" \
                        -e 'onstart=uncollapse' \
                        -title "OSD"

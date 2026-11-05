#!/usr/bin/env bash

# Define colors and fonts (Xft fork syntax)
BG="#1a1b26"
FG="#c0caf5"
FONT="Ubuntu:size=11:style=Bold"

# The loop generating your bar data
while true; do
    DATETIME=$(date +"%A, %B %d - %H:%M:%S")
    UPTIME=$(uptime -p | sed 's/up //')
    
    # %{c} centers the text. See Step 3 for formatting tags.
    echo "%{c} Uptime: $UPTIME  |  $DATETIME"
    
    sleep 1
done | lemonbar -p -B "$BG" -F "$FG" -f "$FONT" -g "1920x30+0+0"

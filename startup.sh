#!/bin/bash

#
# xmonad startup script will actually run every time the config is recompiled and reloaded
#
# it can be called from the $HOME/.xsession file
# it is current called from inside xmonad startupHook

LOG="${XDG_STATE_HOME:-$HOME/.local/state}/xmonad/startup.log"
mkdir -p "$(dirname "$LOG")"

# Must come before the exec redirect below.
if [ -t 1 ]; then interactive=1; else interactive=0; fi

# Everything from here on (this shell and its children) goes to the log.
exec >>"$LOG" 2>&1 </dev/null

# run everything in the background and return to the caller
# DATE=$(printf "%(%F %T %Z)T")
{
  echo
  echo "======================================="
  echo "=== startup $(date '+%F %T %Z') ==="
  echo "======================================="
  echo

  # tray / status bar =>> choose 'polybar' (preferred) or 'trayer' or 'taffybar'
  BAR=polybar

  function CommandExists() {
      command -v "$1" >/dev/null 2>&1
  }

  function CommandRunning() {
      pgrep "$1" >/dev/null 2>&1
  }

  function ExistsAndNotRunning() {
      CommandExists "$1" && ! CommandRunning "$1"
  }

  function start() {
    local name=$1
    shift
    {
      "$name" "$@" 2>&1 | while IFS= read -r line; do
        printf '%s[%(%F %T)T]: %s\n' "$name" -1 "$line"
      done
    } &
  }

  # kill any old trays and start a new one
  pkill trayer
  pkill polybar
  pkill taffybar
  if [[ $BAR == 'trayer' ]]; then
      if ExistsAndNotRunning trayer ]; then
          start trayer --edge top \
              --align right \
              --SetDockType true \
              --SetPartialStrut true \
              --expand true \
              --width 99% \
              --margin 10 \
              --transparent true \
              --tint 0x5f5f5f \
              --height 26 \
              --monitor 0
      fi
  fi

  # use polybar for System tray. Config in $HOME/.config/polybar
  if [[ $BAR == 'polybar' ]]; then
      if ExistsAndNotRunning polybar ]; then
          start polybar -r
      fi
  fi

  # Taffybar
  if [[ $BAR == 'taffybar' ]]; then
    if ExistsAndNotRunning taffybar ; then
        start taffybar
    fi
  fi

  # Power manager
  if ExistsAndNotRunning xfce4-power-manager; then
      start xfce4-power-manager
  fi

  # Set the default X cursor to the usual pointer
  if CommandExists xsetroot; then
      start xsetroot -cursor_name left_ptr
  fi


  # Redshift
  if ExistsAndNotRunning redshift; then
      start redshift
  fi

  # Autolock
  # if ExistsAndNotRunning xautolock ; then
  # xautolock -time 1 -locker "if ! grep 'RUNNING' /proc/asound/card*/pcm*/sub*/status;then xscreensaver-command -lock; else echo 'Sound on'; fi"
  # fi

  # Wallpaper
  if CommandExists feh; then
      start feh --no-fehbg --bg-scale ~/Pictures/bkg3_bkg5.png
  elif ExistsAndNotRunning nitrogen; then
      start nitrogen --restore
  fi

  # Screensaver
  if ExistsAndNotRunning xscreensaver; then
      start xscreensaver -no-splash
  fi

  # picom
  if ExistsAndNotRunning picom; then
      start picom
  fi

  # Network Applet
  if ExistsAndNotRunning nm-applet; then
      start nm-applet
  fi

  # Bluetooth Applet
  if ExistsAndNotRunning blueman-applet; then
      start blueman-applet
  fi

  # Google Drive
  if ExistsAndNotRunning insync; then
      start insync
  fi

  # parcellite GTK+ clipboard manager
  if ExistsAndNotRunning parcellite; then
      start parcellite -d
  fi

  # polkit gnome authenticator for the GUI pop-up to ask for root password
  # i.e. when using Add/Remove Software application
  if ! CommandRunning polkit-gnome; then
      if CommandExists /usr/lib/polkit-gnome/polkit-gnome-authentication-agent-1; then
          start /usr/lib/polkit-gnome/polkit-gnome-authentication-agent-1
      fi
  fi

  exit 0
} &

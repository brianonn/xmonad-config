-- xmonad config used by Malcolm MD
-- https://github.com/randomthought/xmonad-config

-- modified by Brian A. Onn <brian.a.onn@gmail.com>

-- compiler pragma
-- allows:  ( dogName :: String ) = "Woofy"
{-# LANGUAGE ScopedTypeVariables #-}

-------------------------------------------------
--- IMPORTS
-------------------------------------------------
    -- Base
import XMonad
import System.IO
import System.Exit
import System.Environment (lookupEnv)
import Control.Monad (when)
-- import System.Taffybar.Hooks.PagerHints (pagerHints)

    -- Actions
import XMonad.Actions.Navigation2D
import XMonad.Actions.UpdatePointer
import XMonad.Actions.ConstrainedResize as Sqr
-- import XMonad.Actions.PerWindowKeys (bindFirst)

    -- Hooks
import XMonad.Hooks.DynamicLog
import XMonad.Hooks.ManageDocks
import XMonad.Hooks.ManageHelpers
import XMonad.Hooks.EwmhDesktops (ewmh)
import XMonad.Hooks.InsertPosition
import XMonad.Hooks.SetWMName

    -- Window Stack
import qualified XMonad.StackSet as W

    -- Layout
import XMonad.Layout.BinarySpacePartition as BSP
import XMonad.Layout.Fullscreen
import XMonad.Layout.Gaps
import XMonad.Layout.GridVariants as GVR
import XMonad.Layout.MultiToggle
import XMonad.Layout.MultiToggle.Instances
import XMonad.Layout.NoBorders
import XMonad.Layout.NoFrillsDecoration
import XMonad.Layout.Renamed
import XMonad.Layout.ResizableTile
import XMonad.Layout.Simplest
import XMonad.Layout.Spacing
import XMonad.Layout.SubLayouts
import XMonad.Layout.Tabbed
import XMonad.Layout.WindowNavigation
-- import XMonad.Layout.ThreeColumns
-- import XMonad.Layout.VoidBorders
-- import XMonad.Layout.ZoomRow

    -- Utilities
import qualified XMonad.Util.ExtensibleState as XS
import XMonad.Util.Run(spawnPipe, safeSpawn)
import XMonad.Util.Cursor
import XMonad.Util.NamedScratchpad
  ( NamedScratchpad (NS), namedScratchpadAction,
    namedScratchpadManageHook, customFloating,
  )
import XMonad.Util.Types as Direction
-- import XMonad.Util.EZConfig(additionalKeys)

    -- Data
import Data.Ratio ((%))
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Map        as M
-- import qualified Data.List as L

    -- Prompt
import XMonad.Prompt.ConfirmPrompt (confirmPrompt)
import XMonad.Prompt
  ( XPConfig, XPPosition (CenteredAt), alwaysHighlight, bgColor, bgHLight, fgColor,
    fgHLight, font, height, position, promptBorderWidth,
  )

-- for xF86XK_AudioXXXXXXX media keys
import Graphics.X11.ExtraTypes.XF86

-- these are my local from ./lib (hopefully)
import BorderColors

----------------------------mupdf--------------------------------------------
-- import XMonad.Hooks.EwmhDesktopTerminals

-- The preferred terminal program, which is used in a binding below and by
-- certain contrib modules.
myTerminal = "wezterm start"

-- choose a terminal , bound to CTRL+ALT+T . Launched a shell script from my ~/.local/bin
myTerminalChooser = "/home/brian/.local/bin/terminal-chooser --gui"

-- The command to lock the screen or show the screensaver.
-- myScreensaver = "dm-tool switch-to-greeter"
myScreensaver = "xscreensaver-command -suspend"

------------------------------------------------------------------------
-- Screenshots
--
myScreenshotFileTemplate = "/home/brian/Pictures/Screenshots/Screenshot from %F %H-%M-%S.png"
myScreenshotBinary = "scrot -F '" ++ myScreenshotFileTemplate ++ "' "

-- The command to take a active window screenshot
myWindowScreenshot = myScreenshotBinary ++ "-u"

-- The command to take a selective screenshot, where you select
-- what you'd like to capture on the screen.
mySelectScreenshot = myScreenshotBinary ++ "-l style=solid,width=3,color=red -s"

-- The command to take a fullscreen screenshot.
myFullScreenshotDisplay0 = myScreenshotBinary ++ "-b -a 0,0,1920,1080"
myFullScreenshotDisplay1 = myScreenshotBinary ++ "-b -a 1920,0,1920,1080"
-- myFullScreenshot = myFullScreenshotDisplay1

------------------------------------------------------------------------
-- The command to use as a launcher, to launch commands that don't have
-- preset keybindings.
myLauncher = "rofi -max-history-size 5 -sidebar-mode -parse-hosts -show-icons -show combi -combi-modes drun,window,ssh"
-- myNavigator     = "chromium"
-- myEditor        = "emacs -f server-start"

------------------------------------------------------------------------
-- mixer/multimedia commands
myOSD      = "dzen2 -ta c -p 1 -x 975 -y 600 -w 275 -fg '#fdf6e3' -bg '#b58900' -h 50 -fn roboto-24"
myOSDpct   = "dzen2 -ta c -p 1 -x 1075 -y 600 -w 100 -fg '#fdf6e3' -bg '#b58900' -h 50 -fn roboto-24"

mmMixerCmd = "$HOME/.config/xmonad/bin/amixer.sh"
mmLower = mmMixerCmd ++ " lower"
mmRaise = mmMixerCmd ++ " raise"
mmToggleMute = mmMixerCmd ++ " togglemute"
mmPlayPause = mmMixerCmd ++ " toggleplay"
mmPrevious = mmMixerCmd ++ " previous"
mmNext = mmMixerCmd ++ " next"
mmEject = "eject -T"

------------------------------------------------------------------------
-- Monitor Brightness
--
-- Define our brightness state type for saving across reloads/restarts
newtype BrightnessState = BrightnessState Double deriving (Show, Read, Typeable)

-- Set the default initial value to 0.85 when xmonad loads
instance ExtensionClass BrightnessState where
    initialValue = BrightnessState 0.85

modifyBrightness :: Double -> X ()
modifyBrightness delta = do
    BrightnessState current <- XS.get -- get the curent state

    let rawNew = current + delta
        clampedNew = max 0.0 (min 1.0 rawNew) -- clamped new value

        -- Round to 2 decimal places and convert it to a string
        roundedNew = fromIntegral (floor (clampedNew * 100 + 0.5) :: Int) / 100.0
        brightnessStr = show roundedNew

    XS.put (BrightnessState roundedNew)  -- put it into saved state
    safeSpawn "xrandr" ["--output", "HDMI1", "--brightness", brightnessStr]

------------------------------------------------------------------------
-- Custom helper functions for visual balance (used in the keymap)
-- (up 0.15)  and (down 0.15)
up :: Double -> Double
up x = x

down :: Double -> Double
down x = -x

------------------------------------------------------------------------
-- Workspaces
-- The default number of workspaces (virtual screens) and their names.
--
namedWorkspaces :: [[Char]]
namedWorkspaces = ["1: web","2: term","3: code","4: devtools","5: vm", "6: chat"]
anonymousWorkspaces :: [Int]
anonymousWorkspaces = [7..9]
myWorkspaces :: [[Char]]
myWorkspaces =  namedWorkspaces ++ map show anonymousWorkspaces


------------------------------------------------------------------------
-- Layouts
-- You can specify and transform your layouts by modifying these values.
-- If you change layout bindings be sure to use 'mod-shift-space' after
-- restarting (with 'mod-q') to reset your layout state to the new
-- defaults, as xmonad preserves your old layout settings by default.
--
-- The available layouts.  Note that each layout is separated by |||,
-- which denotes layout choice.

outerGaps    = 5
myGaps       = gaps [(Direction.U, outerGaps), (Direction.R, outerGaps), (Direction.L, outerGaps), (Direction.D, outerGaps)]
addSpace     = renamed [CutWordsLeft 2] . spacing gap

tabLayout    = renamed [Replace "Tabbed"]
               $ addTopBar
               $ myGaps
               $ tabbed shrinkText myTabTheme

bsp          = renamed [Replace "BSP"] -- renamed [CutWordsLeft 1]
               $ windowNavigation
               $ addTabs shrinkText myTabTheme
               $ subLayout [] Simplest
               $ myGaps
               $ addSpace (BSP.emptyBSP)

full         = renamed [Replace "Fullscreen"]
               $ noBorders (Full)

horizontal   = renamed [Replace "Horizontal"] -- horizontal tiled with a small master region at the top
               $ Tall 1 (1/2) (3/100)         -- (can be used for a quick-action button bar / status bar)

vertical     = renamed [Replace "Vertical"]   -- vertical tiled with a small master region at the left side
               $ Mirror horizontal            -- (can be used for a quick-action button bar / status bar)

pdfLayout1   = renamed [Replace "PDF Odd/Even"] $ ResizableTall 1 (3/100) (7/8) []
pdfLayout2   = renamed [Replace "PDF Two Docs"] $ SplitGrid GVR.L 1 2 (7/8) (16/10) (3/100)
pdfLayouts   = pdfLayout1 ||| pdfLayout2

layouts      = avoidStruts ( bsp ||| tabLayout ||| full ||| pdfLayouts ||| horizontal ||| vertical )

myLayout     = smartBorders
               $ mkToggle (NOBORDERS ?? FULL ?? EOT)
               $ layouts

-- myLayout    = lessBorders Never $ layouts
-- myLayout    = smartBorders $ layouts

myNav2DConf = def
    { defaultTiledNavigation    = centerNavigation
    , floatNavigation           = centerNavigation
    , screenNavigation          = lineNavigation
    , layoutNavigation          = [("Full", centerNavigation)
    -- line/center same results   ,("Tabs", lineNavigation)
    --                            ,("Tabs", centerNavigation)
                                  ]
    , unmappedWindowRect        = [("Full", singleWindowRect)
    -- works but breaks tab deco  ,("Tabs", singleWindowRect)
    -- doesn't work but deco ok   ,("Tabs", fullScreenRect)
                                  ]
    }


------------------------------------------------------------------------
-- Colors and borders

base03  = "#002b36"
-- base02  = "#073642"
-- base01  = "#586e75"
-- base00  = "#657b83"
-- base0   = "#839496"
-- base1   = "#93a1a1"
-- base2   = "#eee8d5"
-- base3   = "#fdf6e3"
gold1   = "#68502e"
-- gold2   = "#b58900"
gold3   = "#d69131"
-- orange  = "#cb4b16"
red     = "#dc322f"
-- magenta = "#d33682"
-- violet  = "#6c71c4"
-- blue    = "#268bd2"
-- cyan    = "#2aa198"
-- green   = "#859900"

myNormalBorderColor     = "#111111" -- gold1
myFocusedBorderColor    = "#8489ff" -- gold3
-- floatingBorderColor    = "#e489ff"
-- floatingBorderColor    = "#51afaf"
floatingBorderColor    = gold3
masterBorderColor      = "#1188ff"

active      = gold3
inactive    = gold1
activeWarn  = red

-- Color of current window title in xmobar.
xmobarTitleColor = "#C678DD"

-- Color of current workspace in xmobar.
xmobarCurrentWorkspaceColor = "#51AFEF"

-- sizes
gap         = 5
topbar      = 5
border      = 1
-- prompt      = 20
-- status      = 20

-- Width of the window border in pixels.
myBorderWidth = border

-- myFont      = "-*-Zekton-medium-*-*-*-*-160-*-*-*-*-*-*"
-- myBigFont   = "-*-Zekton-medium-*-*-*-*-240-*-*-*-*-*-*"
myFont      = "xft:Zekton:size=9:bold:antialias=true"
-- myFont      = "xft:Hack:regular:size=12:antialias=true:hinting=true"
myBigFont   = "xft:Zekton:size=16:bold:antialias=true"
-- myWideFont  = "xft:Eurostar Black Extended:"
--             ++ "style=Regular:pixelsize=180:hinting=true"

-- this is a "fake title" used as a highlight bar in lieu of full borders
-- (I find this a cleaner and less visually intrusive solution)
topBarTheme = def
    {
      fontName              = myFont
    , inactiveBorderColor   = inactive
    , inactiveColor         = inactive
    , inactiveTextColor     = inactive
    , activeBorderColor     = active
    , activeColor           = active
    , activeTextColor       = active
    , urgentBorderColor     = red
    , urgentTextColor       = gold3
    , decoHeight            = topbar
    }

addTopBar =  noFrillsDeco shrinkText topBarTheme

myTabTheme = def
    { fontName              = myFont
    , activeColor           = active
    , inactiveColor         = inactive
    , activeBorderColor     = active
    , inactiveBorderColor   = inactive
    , activeTextColor       = base03
    , inactiveTextColor     = gold3
    }

curLayout :: X String
curLayout = gets windowset >>= return . description . W.layout . W.workspace . W.current

------------------------------------------------------------------------
-- Key bindings
--
-- modMask lets you specify which modkey you want to use. The default
-- is mod1Mask ("left alt").  You may also consider using mod3Mask
-- ("right alt"), which does not conflict with emacs keybindings. The
-- "windows key" is usually mod4Mask.
--
myModMask = mod4Mask
altMask = mod1Mask

myKeys conf@(XConfig {XMonad.modMask = modmask}) = M.fromList $
  ----------------------------------------------------------------------
  -- Custom key bindings
  --

  -- Start a terminal.  Terminal to start is specified by myTerminal variable.
  [ ((modmask, xK_Return),
     spawn $ XMonad.terminal conf)

  -- Launch a terminal chooser
  , ((controlMask .|. altMask, xK_t), spawn myTerminalChooser)

  -- Start a scratchpad terminal
  , ((modmask .|. shiftMask, xK_Return),
     -- namedScratchpadAction myScratchPads (NS.name scratchTerminal))
     namedScratchpadAction myScratchPads "scratchterm")

  -- Lock the screen using command specified by myScreensaver.
  , ((modmask, xK_0),
     spawn myScreensaver)

  -- Spawn the launcher using command specified by myLauncher.
  -- Use this to launch programs without a key binding.
  , ((modmask, xK_p),
     spawn myLauncher)

  -- Take an active window screenshot using the command specified by myWindowScreenshot.
  , ((altMask, xK_Print),
     spawn myWindowScreenshot)

  -- Take a selective screenshot using the command specified by mySelectScreenshot.
  , ((shiftMask, xK_Print),
     spawn mySelectScreenshot)

  -- Take a full screenshot using the command specified by myFullScreenshot.
  , ((0, xK_Print),
     sequence_ [
        spawn myFullScreenshotDisplay0
        , spawn myFullScreenshotDisplay1
     ])

  -- Toggle current focus window to fullscreen, noborders
  , ((modmask, xK_f), sendMessage $ Toggle FULL)
  -- , ((modmask, xK_f), sendMessage $ JumpToLayout "Fullscreen")

  -- Calculator
  , ((modmask, xK_c), namedScratchpadAction myScratchPads "calc")

  -- Brightness Up.
  , ((0, xF86XK_MonBrightnessUp),
    modifyBrightness (up 0.05))

  --  Brightness Down.
  , ((0, xF86XK_MonBrightnessDown),
    modifyBrightness (down 0.05))

  -- Mute volume.
  , ((0, xF86XK_AudioMute),
     spawn$mmToggleMute++"|"++myOSD)

  -- Decrease volume.
  , ((0, xF86XK_AudioLowerVolume),
     spawn$mmLower++"|"++myOSDpct)

  -- Increase volume.
  , ((0, xF86XK_AudioRaiseVolume),
     spawn$mmRaise++"|"++myOSDpct)

  -- Audio previous.
  , ((0, 0x1008FF16),
     spawn$mmPrevious++"|"++myOSD)

  -- Play/pause.
  , ((0, 0x1008FF14),
     spawn$mmPlayPause++"|"++myOSD)

  -- Audio next.
  , ((0, 0x1008FF17),
     spawn$mmNext++"|"++myOSD)

  -- Eject CD tray.
  , ((0, 0x1008FF2C),
     spawn mmEject)

  --------------------------------------------------------------------
  -- "Standard" xmonad key bindings
  --

  -- Cycle through the available layout algorithms.
  , ((modmask, xK_space),
--     sendMessage NextLayout >> (curLayout >>= \d->spawn$"xmessage "++d))
     sendMessage NextLayout >> (curLayout >>= \d->spawn$"echo "++d++"|"++myOSD))

  --  Reset the layouts on the current workspace to default.
  , ((modmask .|. shiftMask, xK_space),
     setLayout $ XMonad.layoutHook conf)

  -- Resize viewed windows to the correct size.
  , ((modmask, xK_n),
     refresh)

  -- Move focus to the next window.
  , ((modmask, xK_j),
     windows W.focusDown)

  -- Move focus to the previous window.
  , ((modmask, xK_k),
     windows W.focusUp  )

  -- Move focus to the master window.
  , ((modmask, xK_m),
     windows W.focusMaster  )

  -- Swap the focused window and the master window.
  , ((modmask .|. shiftMask, xK_s),
     windows W.swapMaster)

  -- Swap the focused window with the next window.
  , ((modmask .|. shiftMask, xK_j),
     windows W.swapDown  )

  -- Swap the focused window with the previous window.
  , ((modmask .|. shiftMask, xK_k),
     windows W.swapUp    )

  -- Shrink the master area.
  , ((modmask, xK_h),
     sendMessage Shrink)

  -- Expand the master area.
  , ((modmask, xK_l),
     sendMessage Expand)

  -- Push a window back into tiling.
  , ((modmask, xK_t),
     withFocused $ windows . W.sink)

  -- Increment the number of windows in the master area.
  , ((modmask, xK_comma),
     sendMessage (IncMasterN 1))

  -- Decrement the number of windows in the master area.
  , ((modmask, xK_period),
     sendMessage (IncMasterN (-1)))

  -- Toggle the status bar gap.
  -- TODO: update this binding with avoidStruts, ((modmask, xK_b),

  -- Close focused window.
  , ((modmask .|. shiftMask, xK_c),
     kill)

  -- Quit xmonad.
  , ((modmask .|. shiftMask, xK_q),
     confirmPrompt amberXPConfig "exit XMonad?" (io exitSuccess))

  -- Restart xmonad.
  , ((modmask, xK_q),
     spawn "notify-send 'configuration xmonad.hs' 'starting recompile...' -i builder -a xmonad && xmonad --recompile && xmonad --restart")
  ]
  ++

  -- mod-[1..9], Switch to workspace N
  -- mod-shift-[1..9], Move client to workspace N
  [((m .|. modmask, k), windows $ f i)
      | (i, k) <- zip (XMonad.workspaces conf) [xK_1 .. xK_9]
      , (f, m) <- [(W.greedyView, 0), (W.shift, shiftMask)]]
  ++

  -- mod-{w,e,r}, Switch to physical/Xinerama screens 1, 2, or 3
  -- mod-shift-{w,e,r}, Move client to screen 1, 2, or 3
  [((m .|. modmask, key), screenWorkspace sc >>= flip whenJust (windows . f))
      | (key, sc) <- zip [xK_w, xK_e, xK_r] [0..]
      , (f, m) <- [(W.view, 0), (W.shift, shiftMask)]]


  ++
  -- Bindings for manage sub tabs in layouts please checkout the link below for reference
  -- https://hackage.haskell.org/package/xmonad-contrib-0.13/docs/XMonad-Layout-SubLayouts.html
  [
    -- Tab current focused window with the window to the left
    ((modmask .|. controlMask, xK_h), sendMessage $ pullGroup Direction.L)
    -- Tab current focused window with the window to the right
  , ((modmask .|. controlMask, xK_l), sendMessage $ pullGroup Direction.R)
    -- Tab current focused window with the window above
  , ((modmask .|. controlMask, xK_k), sendMessage $ pullGroup Direction.U)
    -- Tab current focused window with the window below
  , ((modmask .|. controlMask, xK_j), sendMessage $ pullGroup Direction.D)

  -- Tab (Group) all windows in the current workspace with current window as the focus
  , ((modmask .|. controlMask, xK_t), withFocused (sendMessage . MergeAll))  -- Tab All
  , ((modmask .|. controlMask, xK_g), withFocused (sendMessage . MergeAll))  -- Group All
  , ((modmask .|. controlMask, xK_m), withFocused (sendMessage . MergeAll))  -- Move All ??
  -- Un-Tab (Un-Group) the current tabbed windows
  , ((modmask .|. controlMask, xK_u), withFocused (sendMessage . UnMerge))

  -- Toggle through tabs from the right
  , ((modmask, xK_Tab), onGroup W.focusDown')
  ]

  ++
  -- Some bindings for BinarySpacePartition
  -- https://github.com/benweitzman/BinarySpacePartition
  [
    ((modmask .|. controlMask,               xK_Right ), sendMessage $ ExpandTowards Direction.R)
  , ((modmask .|. controlMask .|. shiftMask, xK_Right ), sendMessage $ ShrinkFrom Direction.R)
  , ((modmask .|. controlMask,               xK_Left  ), sendMessage $ ExpandTowards Direction.L)
  , ((modmask .|. controlMask .|. shiftMask, xK_Left  ), sendMessage $ ShrinkFrom Direction.L)
  , ((modmask .|. controlMask,               xK_Down  ), sendMessage $ ExpandTowards Direction.D)
  , ((modmask .|. controlMask .|. shiftMask, xK_Down  ), sendMessage $ ShrinkFrom Direction.D)
  , ((modmask .|. controlMask,               xK_Up    ), sendMessage $ ExpandTowards Direction.U)
  , ((modmask .|. controlMask .|. shiftMask, xK_Up    ), sendMessage $ ShrinkFrom Direction.U)
  , ((modmask,                               xK_r     ), sendMessage BSP.Rotate)
  , ((modmask,                               xK_s     ), sendMessage BSP.Swap)
  -- , ((modmask,                               xK_n     ), sendMessage BSP.FocusParent)
  -- , ((modmask .|. controlMask,               xK_n     ), sendMessage BSP.SelectNode)
  -- , ((modmask .|. shiftMask,                 xK_n     ), sendMessage BSP.MoveNode)
  ]

------------------------------------------------------------------------
-- Prompt
xPConfig :: XPConfig
xPConfig =
  def
    { bgColor           = "#0010af",
      fgColor           = "#c8d8d8",
      bgHLight          = "#c8d8d8",
      fgHLight          = "#0010af",
      position          = CenteredAt 0.5 0.25,
      height            = 150,
      alwaysHighlight   = True,
      promptBorderWidth = 5,
      font              = "xft:monospace:size=12"
    }
amberXPConfig :: XPConfig
amberXPConfig =
  xPConfig { fgColor   = "#000000",
             bgColor   = "#ca8f2d",
             fgHLight  = "#eaaf4c",
             bgHLight  = "#ca8f2d",
             font      = myBigFont
           }

------------------------------------------------------------------------
-- Focus rules
-- True if your focus should follow your mouse cursor.
--
myFocusFollowsMouse :: Bool
myFocusFollowsMouse = True

------------------------------------------------------------------------
-- Mouse bindings
--
myMouseBindings (XConfig {XMonad.modMask = modmask}) = M.fromList $
  [
    -- mod-button1, Set the window to floating mode and move by dragging
    ((modmask, button1),
     (\w -> focus w >> mouseMoveWindow w))

    -- mod-button3, Set the window to floating mode and resize by dragging
    , ((modmask, button3),
       (\w -> focus w >> Sqr.mouseResizeWindow w False))

    -- shift-mod-button3, Set the window to floating mode and resize by dragging, constrained aspect
    , ((modmask .|. shiftMask, button3),
       (\w -> focus w >> Sqr.mouseResizeWindow w False))

    -- bind zoom in/out to the mouse scroll wheel (button4 and button5)
    -- Mod + Scroll Up: Zoom In
    , ((modmask, button4), \_ -> spawn "~/.local/bin/xrandr-zoom.sh in")

    -- Mod + Scroll Down: Zoom Out
    , ((modmask, button5), \_ -> spawn "~/.local/bin/xrandr-zoom.sh out")

    -- Mod + Middle Mouse: Zoom Reset
    , ((modmask, button2), \_ -> spawn "~/.local/bin/xrandr-zoom.sh reset")

  ]

-- center float with a specific width-to-height ratio
doCenteredFloat :: Rational -> Rational -> ManageHook
doCenteredFloat thewidth theheight =
  doRectFloat (W.RationalRect x y thewidth theheight)
    where
      x :: Rational
      x = (1 - thewidth) / 2

      y :: Rational
      y = (1 - theheight) / 2

-- shift a window to a workspace and view it
doShiftAndView :: WorkspaceId -> ManageHook
doShiftAndView = (<+>) <$> doShift <*> (doF . W.view)

------------------------------------------------------------------------
-- Window rules
-- Execute arbitrary actions and WindowSet manipulations when managing
-- a new window. You can use this to, for example, always float a
-- particular program, or have a client always appear on a particular
-- workspace.
--
-- To find the property name associated with a program, use
-- > xprop | grep WM_CLASS
-- and click on the client you're interested in.
-- WM_CLASS(STRING) = "chrome", "Chromium"
--                     ^^^^^^    ^^^^^^^^
--                     ^^^^^^    ````````-- className
--                     ``````-------------- appName
--
-- To match on the WM_NAME, you can use 'title' in the same way that
-- 'className' and 'resource' are used below.
--
myManageHook = composeAll
    [
    --
    -- IGNORE THESE ONE
    --
      resource  =? "desktop_window"   --> doIgnore
    , resource  =? "kdesktop"         --> doIgnore
    , className =? "stalonetray"      --> doIgnore
    --
    , chrome                          --> doShift "1: web"
    , firefox                         --> doShift "1: web"
    , firefox <&&> resource =? "Devtools" --> doShift "4: devtools" >> doFloat
    , ( chrome <||> firefox ) <&&> role =? "pop-up"    --> doCenterFloat
    --
    , codeEditor                      --> doShiftAndView "3: code"

    , className =? "mpv"              --> doRectFloat (W.RationalRect (1 % 4) (1 % 4) (1 % 2) (1 % 2))
    , className =? "gimp-2.10" <&&> role =? "gimp-image-window-1"  --> doShift "8"
    -- , className =? "gimp-2.10"        --> doCenterFloat >> H.insertPosition H.Above H.Newer
    -- , className =? "file-pdf-load"    --> doCenterFloat >> H.insertPosition H.Above H.Newer
    , className =? "Virt-manager" <&&> title =? "Virtual Machine Manager" --> doShift "5: vm"
    , className =? "Virt-manager" <&&> title /=? "Virtual Machine Manager" --> doShift "6"
    , className =? "VirtualBox"       --> doShift "5: vm"
    , className =? "Xchat"            --> doShift "6: chat"
    --
    -- Floaters
    --
    , className =? "Xmessage"         --> doCenterFloat
    , className =? "Gxmessage"        --> doCenterFloat
    , className =? "Galculator"       --> doCenterFloat
    , resource  =? "gpicview"         --> doCenterFloat
    , className =? "MPlayer"          --> doCenterFloat
    , className =? "Pavucontrol"      --> doCenterFloat
    , className =? "Mate-power-preferences"       --> doCenterFloat
    , className =? "Xfce4-power-manager-settings" --> doCenterFloat
    , namedScratchpadManageHook myScratchPads
    , isDialog                        --> doCenterFloat
    , isFullscreen                    --> (doF W.focusDown <+> doFullFloat)
    ]
  where
    role = stringProperty "WM_WINDOW_ROLE"
    name = stringProperty "WM_NAME"
    client = stringProperty "WM_CLIENT_MACHINE"
    firefox = (`elem` ["firefox", "Firefox", "navigator", "Navigator"]) <$> className  -- True if className is an element of...
    chrome = (`elem` ["chrome", "chromium", "Google-chrome", "Chromium"]) <$> className
    codeEditor = (`elem` ["code-oss", "Code-oss", "code", "Code", "emacs", "Emacs"]) <$> className


------------------------------------------------------------------------
-- Status bars and logging
-- Perform an arbitrary action on each internal state change or X event.
-- See the 'DynamicLog' extension for examples.
--
-- To emulate dwm's status bar
--
-- > logHook = dynamicLogDzen
--


------------------------------------------------------------------------
-- Startup hook
-- Perform an arbitrary action each time xmonad starts or is restarted
-- with mod-q.  Used by, e.g., XMonad.Layout.PerWorkspace to initialize
-- per-workspace layout choices.
--
-- Anything in here will run anytime the xmonad.hs file is recompiled and reloaded.
-- So make sure that the external commands started do not launch more than once or are OK if they do

--Toggle writing current PATH to debug file on startup/recompile
debugPath :: Bool
debugPath = False  -- Set to False when not debugging the PATH

logCurrentPath :: X ()
logCurrentPath = liftIO $ do
    pathVal <- fromMaybe "" <$> lookupEnv "PATH"
    writeFile "/tmp/xmonad-PATH-debug.txt" (pathVal ++ "\n")

myStartupHook :: X ()
myStartupHook = do
  when debugPath logCurrentPath
  setDefaultCursor xC_left_ptr
  setWMName "LG3D"
  spawn     "/bin/bash ~/.config/xmonad/startup.sh"

---------------------------------------------------
-- Log hook is run after every window change event.
-- This is useful for custom actions on the current windowset
-- pass in the statusbar handle from spawnPipe
myLogHook :: X ()
myLogHook = do
  updatePointer (0.75, 0.75) (0.75, 0.75)
  colorWhen isMaster masterBorderColor
  colorWhen isFloating floatingBorderColor

---------------------------------------------------
-- | Is the focused window the \"master window\" of the current workspace?
-- XMonad tiling layouts W.inegrate' returns a list of windows in layout
--   order and the master is the first window in the list.
--   So we return nothing or the first in the list
isMaster :: Query Bool
isMaster = ask >>= (\w -> liftX $ withWindowSet $ \ws -> return $ Just w == master ws)
  where
    master :: WindowSet -> Maybe Window
    master ws = listToMaybe $ W.integrate' $ W.stack $ W.workspace $ W.current ws
--    master ws =
--        case W.integrate' $ W.stack $ W.workspace $ W.current ws of
--             [] -> Nothing
--             (x:_) -> Just x -- underscore means "ignore the rest" kinda like (car:cdr)

-- | Is the focused window a floating window?
isFloating :: Query Bool
isFloating = ask >>= (\w -> liftX $ withWindowSet $ \ws -> return $ M.member w $ W.floating ws)

----------------------------------------------------
--ifBrowser :: X () -> X () -> X ()
--ifBrowser thenX elseX =
--  withFocused $ \w -> do
--    c <- runQuery className w
--    if c == "Chromium-browser"
--      then thenX
--      else elseX
--------------------------------------------------
-- goal here is to set the floating windows border to a different color so that
-- I know it was floating.  Too many times a window is floating and I don't know it
-- also could be nice to set a sudo window border to red color  ! :)
-- the functions isFloating and the managehook is not working
--doSetBorderColor :: String -> ManageHook
-- doSetBorderColor color = do
--   withFocused $ \windowId -> do
--     dpy <- asks display
--     setWindowBorderWithFallback $ dpy -> String -> Pixel -> X ()
--     -- use setWindowBorderWithFallback :: Display -> Window -> String -> Pixel -> X ()


------------------------------------------------------------------------
-- Run xmonad with all the defaults we set up.
--
main :: IO ()
main = do
  xmonad
    $ docks
    $ withNavigation2DConfig myNav2DConf
    $ additionalNav2DKeys
      (xK_Up, xK_Left, xK_Down, xK_Right)
      [ (mod4Mask, windowGo),
        (mod4Mask .|. shiftMask, windowSwap)
      ]
      False
    -- \$ ewmhFullscreen -- fullscreenEventHook is deprecated, use this instead and remove from defaults.
    $ ewmh
    -- \$ pagerHints -- uncomment to use taffybar
    $ defaults

------------------------------------------------------------------------
--- SCRATCHPADS
------------------------------------------------------------------------
myScratchPads =
  [ NS "calc" spawnCalc findCalc manageCalc,
    scratchTerminal
  ]
  where
    spawnCalc  = "galculator"
    findCalc   = resource =? "galculator"
    manageCalc = customFloating $ W.RationalRect l t w h
      where
        h = 0.9
        w = 0.9
        t = 0.95 - h
        l = 0.95 - w

    ( scratchTerminal :: NamedScratchpad ) =
      NS name command (appName =? name) (doCenteredFloat 0.5 0.2)
      where
        ( name :: String ) = "scratchterm"
        ( command :: String ) = "wezterm start --class " ++ name

------------------------------------------------------------------------
-- Combine it all together
-- A structure containing your configuration settings, overriding
-- fields in the default config. Any you don't override, will
-- use the defaults defined in xmonad/XMonad/Config.hs
--
-- No need to modify this.
--
defaults = def {
    -- simple stuff
    terminal             = myTerminal
    , focusFollowsMouse  = myFocusFollowsMouse
    , borderWidth        = myBorderWidth
    , modMask            = myModMask
    , workspaces         = myWorkspaces
    , normalBorderColor  = myNormalBorderColor
    , focusedBorderColor = myFocusedBorderColor

    -- , key bindings
    , keys               = myKeys
    , mouseBindings      = myMouseBindings

    -- , hooks, layouts
    , layoutHook         = myLayout
    , handleEventHook    = fullscreenEventHook
    , manageHook         = insertPosition Below Newer <+> manageDocks <+> myManageHook
    , startupHook        = myStartupHook
    , logHook            = myLogHook
}

------------------------------------------------------------------------
-- Somethings I would like TODO
--
-- use sendkeys and isBrowser to detect when focus is "chromium"
-- and send key combination Ctrl + L, + C, + W, + N, + V, and Enter
-- this will "move to url bar, copy url, close current window
-- open new window, paste url"
-- effectively tearing off the current tab into it's own window
-- assign this to a key binding because there is no default keyboard
-- shortcut within chromium to do this directly.

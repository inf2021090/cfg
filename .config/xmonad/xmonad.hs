import XMonad

import XMonad.Layout.Spacing (spacingRaw, Border(..))
import XMonad.Layout.ThreeColumns
import XMonad.Layout.Grid
import XMonad.Layout.Tabbed

import XMonad.Util.EZConfig (additionalKeysP)
import XMonad.Util.SpawnOnce (spawnOnce)
import XMonad.Util.NamedScratchpad
import XMonad.Util.WorkspaceCompare (filterOutWs)

import XMonad.Hooks.DynamicLog
import XMonad.Hooks.OnPropertyChange (onXPropertyChange)
import XMonad.Hooks.StatusBar
import XMonad.Hooks.StatusBar.PP
import XMonad.Hooks.EwmhDesktops
import XMonad.Hooks.ManageDocks (ToggleStruts(..), avoidStruts, docks, manageDocks)
import XMonad.Hooks.ManageHelpers (doRectFloat, doCenterFloat, isDialog, currentWs)

import qualified XMonad.StackSet as W
import qualified Data.Map as M

myModMask :: KeyMask
myModMask = mod4Mask

myTerminal :: String
myTerminal = "kitty"

myBorderWidth :: Dimension
myBorderWidth = 2

myNormalBorderColor :: String
myNormalBorderColor = "#3b4252"

myFocusedBorderColor :: String
myFocusedBorderColor = "#88c0d0"

myWorkspaces :: [String]
myWorkspaces = ["\62601", "\60161", "\59238 ", "4", "5", "\61204"]

-- Scratchpads
myScratchpads :: [NamedScratchpad]
myScratchpads =
    [ NS "alacritty" "alacritty" (className =? "Alacritty") (customFloating $ W.RationalRect 0.2 0.2 0.6 0.6)
    , NS "spotify"   "spotify"   (className =? "Spotify")   (customFloating $ W.RationalRect 0.1 0.1 0.8 0.8)
    ]

doRaise :: ManageHook
doRaise = doF W.shiftMaster

goOrLaunchVBox :: X ()
goOrLaunchVBox = do
    windows $ W.greedyView "\61204"
    spawn "pgrep -x VirtualBox >/dev/null || virtualbox &"

-- Autostart
myStartupHook :: X ()
myStartupHook = do
    spawnOnce "xrdb -merge ~/.Xresources"
    spawnOnce "nm-applet &"
    spawnOnce "blueman-applet &"
    spawnOnce "copyq &"
    spawnOnce "setxkbmap -layout us,gr,es -option grp:alt_shift_toggle" -- GR-EN-ES
    spawnOnce "$HOME/.config/polybar/launch.sh"
    spawnOnce "feh --bg-scale ~/Pictures/Wallpapers/space.jpg"
    spawnOnce "command -v picom >/dev/null && picom --config ~/.config/picom/picom.conf -b"

-- Layout
myLayout = avoidStruts
         . mySpacing
         $ tiled
       ||| ThreeColMid nmaster delta ratio
       ||| Mirror tiled
	   ||| Grid
       ||| simpleTabbed
       ||| Full
  where
    mySpacing = spacingRaw False (Border 6 6 6 6) True (Border 6 6 6 6) True
    tiled     = Tall nmaster delta ratio
    nmaster   = 1
    ratio     = 1/2
    delta     = 3/100

-- Hookers :P
myManageHook :: ManageHook
myManageHook = composeAll
    [ isVirtualBox           --> doShift "\61204" <+> doCenterFloat <+> doRaise
    , isDialog               --> doCenterFloat <+> doRaise
    , onVBoxWorkspace <&&> fmap not isVirtualBox --> doShift "1"
    ]
  where
    onVBoxWorkspace = currentWs =? "\61204"
    isVirtualBox = className =? "VirtualBox"
               <||> className =? "VirtualBoxVM"
               <||> className =? "VirtualBox Manager"
               <||> className =? "VirtualBox Machine"
               <||> "Oracle" `isPrefixOf` title
    isPrefixOf pref m = fmap (take (length pref)) m >>= (\s -> return (s == pref))

-- Catch Spotify's late WM_CLASS assignment
myHandleEventHook = onXPropertyChange "WM_CLASS" (title =? "Spotify" --> floating)
  where
    floating = customFloating $ W.RationalRect 0.1 0.1 0.8 0.8

-- Shortcuts
myExtraKeys :: [(String, X ())]
myExtraKeys =
    [ ("M-<Return>", namedScratchpadAction myScratchpads "alacritty")
    , ("M-s",        namedScratchpadAction myScratchpads "spotify")
    , ("M-x", spawn "rofi -show power")
    , ("M-o", spawn "XDG_DATA_DIRS=\"/var/lib/snapd/desktop:$XDG_DATA_DIRS\" rofi -show drun")
    , ("M-w", spawn "firefox")
    , ("M-e", spawn "dolphin")
    , ("M-b", sendMessage ToggleStruts >> spawn "polybar-msg cmd toggle")
    , ("<XF86AudioRaiseVolume>", spawn "pactl set-sink-volume @DEFAULT_SINK@ +5%")
    , ("<XF86AudioLowerVolume>", spawn "pactl set-sink-volume @DEFAULT_SINK@ -5%")
    , ("<XF86AudioMute>",        spawn "pactl set-mute @DEFAULT_SINK@ toggle")
    , ("<XF86MonBrightnessUp>",   spawn "brightnessctl s +10%")
    , ("<XF86MonBrightnessDown>", spawn "brightnessctl s 10%-")
    , ("M-6", goOrLaunchVBox)
    , ("M-S-6", return ()) -- stop other windows at 6
    , ("M-q", kill)
    , ("M-S-r", spawn "xmonad --recompile && xmonad --restart")
    ]

-- Mouse support
myMouseBindings :: XConfig Layout -> M.Map (KeyMask, Button) (Window -> X ())
myMouseBindings (XConfig {XMonad.modMask = modm}) = M.fromList
    [ ((modm, button1), (\w -> focus w >> windows W.shiftMaster >> mouseMoveWindow w >> windows W.shiftMaster))
    , ((0, button2), (\w -> focus w >> windows W.shiftMaster))
    , ((modm, button3), (\w -> focus w >> windows W.shiftMaster >> mouseResizeWindow w >> windows W.shiftMaster))
    ]

-- MAIN THING
main :: IO ()
main = xmonad . ewmhFullscreen . addEwmhWorkspaceSort (pure (filterOutWs [scratchpadWorkspaceTag])) . ewmh . docks $ def
    { modMask            = myModMask
    , terminal           = myTerminal
    , borderWidth        = myBorderWidth
    , normalBorderColor  = myNormalBorderColor
    , focusedBorderColor = myFocusedBorderColor
    , layoutHook         = myLayout
    , manageHook         = namedScratchpadManageHook myScratchpads <+> myManageHook <+> manageDocks <+> manageHook def
    , handleEventHook    = myHandleEventHook <+> handleEventHook def
    , startupHook        = myStartupHook
    , workspaces         = myWorkspaces
    , mouseBindings      = myMouseBindings
    }
    `additionalKeysP` myExtraKeys

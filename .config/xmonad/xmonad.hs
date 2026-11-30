import XMonad

import XMonad.Layout.Spacing (spacingRaw, Border(..))

import XMonad.Util.EZConfig (additionalKeysP)
import XMonad.Util.SpawnOnce (spawnOnce)

import XMonad.Hooks.DynamicLog
import XMonad.Hooks.StatusBar
import XMonad.Hooks.StatusBar.PP
import XMonad.Hooks.EwmhDesktops
import XMonad.Hooks.ManageDocks (avoidStruts, docks, manageDocks)
import XMonad.Hooks.ManageHelpers (doRectFloat)

import qualified XMonad.StackSet as W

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
myWorkspaces = ["1", "2", "3", "4", "5", "6"]

-- Autostart
myStartupHook :: X ()
myStartupHook = do
    spawnOnce "setxkbmap -layout us,gr -option grp:alt_shift_toggle" -- GR-EN
    spawnOnce "$HOME/.config/polybar/launch.sh"
    spawnOnce "feh --bg-scale ~/Pictures/Wallpapers/space.jpg"
    spawnOnce "command -v picom >/dev/null && picom --config ~/.config/picom/picom.conf -b"

-- Layout
myLayout = avoidStruts . spacingRaw False (Border 6 6 6 6) True (Border 6 6 6 6) True $
           tiled ||| Mirror tiled ||| Full
  where
     tiled   = Tall nmaster delta ratio
     nmaster = 1      
     ratio   = 1/2    
     delta   = 3/100  

-- Hookers :P
myManageHook :: ManageHook
myManageHook = composeAll
    [ className =? "Alacritty" --> doRectFloat (W.RationalRect 0.2 0.2 0.6 0.6)
    ]

-- Shortcuts
myExtraKeys :: [(String, X ())]
myExtraKeys =
    [ ("M-<Return>", spawn "alacritty")
    , ("M-o", spawn "XDG_DATA_DIRS=\"/var/lib/snapd/desktop:$XDG_DATA_DIRS\" rofi -show drun")
    , ("M-w", spawn "firefox")
    , ("M-e", spawn "dolphin")
    , ("<XF86AudioRaiseVolume>", spawn "pactl set-sink-volume @DEFAULT_SINK@ +5%")
    , ("<XF86AudioLowerVolume>", spawn "pactl set-sink-volume @DEFAULT_SINK@ -5%")
    , ("<XF86AudioMute>",        spawn "pactl set-sink-mute @DEFAULT_SINK@ toggle")
    , ("<XF86MonBrightnessUp>",   spawn "brightnessctl s +10%")
    , ("<XF86MonBrightnessDown>", spawn "brightnessctl s 10%-")
    , ("M-q", kill)
    , ("M-S-r", spawn "xmonad --recompile && xmonad --restart")
    ]

-- MAIN THING
main :: IO ()
main = xmonad . ewmhFullscreen . ewmh . docks $ def
    { modMask            = myModMask
    , terminal           = myTerminal
    , borderWidth        = myBorderWidth
    , normalBorderColor  = myNormalBorderColor
    , focusedBorderColor = myFocusedBorderColor
    , layoutHook         = myLayout
    , manageHook         = myManageHook <+> manageDocks <+> manageHook def
    , startupHook        = myStartupHook
    , workspaces         = myWorkspaces
    }
    `additionalKeysP` myExtraKeys
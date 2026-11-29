import XMonad
import XMonad.Layout.Spacing (spacingRaw, Border(..))
import XMonad.Util.EZConfig (additionalKeysP)
import XMonad.Util.SpawnOnce (spawnOnce)
import XMonad.Hooks.DynamicLog
import XMonad.Hooks.StatusBar
import XMonad.Hooks.StatusBar.PP
import XMonad.Hooks.EwmhDesktops
import XMonad.Hooks.ManageDocks (avoidStruts, docks, manageDocks)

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

-- Autostart
myStartupHook :: X ()
myStartupHook = do
    spawnOnce "setxkbmap -layout us,gr -option grp:alt_shift_toggle" -- GR-EN
    spawnOnce "$HOME/.config/polybar/launch.sh"
    spawnOnce "feh --bg-scale ~/Pictures/Wallpapers/space.jpg"
    spawnOnce "command -v picom >/dev/null && picom --config ~/.config/picom/picom.conf -b"
-- 3. 
myLayout = avoidStruts (tiled ||| Mirror tiled ||| Full)
  where
     tiled   = Tall nmaster delta ratio
     nmaster = 1      
     ratio   = 1/2    
     delta   = 3/100  

 -- 4.
myExtraKeys :: [(String, X ())]
myExtraKeys =
    [ ("M-o", spawn "XDG_DATA_DIRS=\"/var/lib/snapd/desktop:$XDG_DATA_DIRS\" rofi -show drun")
    , ("M-w", spawn "firefox")
    , ("<XF86AudioRaiseVolume>", spawn "pactl set-sink-volume @DEFAULT_SINK@ +5%")
    , ("<XF86AudioLowerVolume>", spawn "pactl set-sink-volume @DEFAULT_SINK@ -5%")
    , ("<XF86AudioMute>",        spawn "pactl set-sink-mute @DEFAULT_SINK@ toggle")
    , ("<XF86MonBrightnessUp>",   spawn "brightnessctl s +10%")
    , ("<XF86MonBrightnessDown>", spawn "brightnessctl s 10%-")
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
    , manageHook         = manageDocks <+> manageHook def
    , startupHook        = myStartupHook
    }
    `additionalKeysP` myExtraKeys

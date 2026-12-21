module UI.Menu where

import Data.List (findIndex, foldl')
import Data.Containers.ListUtils (nubOrd)

import Graphics.Gloss
import Graphics.Gloss.Interface.IO.Display

import Types
import World
import Camera

data MenuAction
  = StartNewGame
  | ResumeGame
  | OpenMainSettings
  | OpenPauseSettings
  | BackToMainMenu
  | BackToPauseMenu
  | SetMenuFps Int
  | ChoosePistol
  | ChooseAutoPistol
  | UpgradeBloodExplosion
  | CloseLootbox

menuItems :: World -> GameMode -> [(String, MenuAction)]
menuItems _ MainMenu =
  [ ("Start New Game", StartNewGame)
  , ("Settings", OpenMainSettings)
  ]
menuItems _ Paused =
  [ ("Resume", ResumeGame)
  , ("Settings", OpenPauseSettings)
  , ("Main Menu", BackToMainMenu)
  ]
menuItems _ MainMenuSettings =
  [ ("FPS limit: 60", SetMenuFps 60)
  , ("FPS limit: 144", SetMenuFps 144)
  , ("Back", BackToMainMenu)
  ]
menuItems _ PauseSettings =
  [ ("FPS limit: 60", SetMenuFps 60)
  , ("FPS limit: 144", SetMenuFps 144)
  , ("Back", BackToPauseMenu)
  ]
menuItems _ LootboxMenu =
  [ ("Pistol", ChoosePistol)
  , ("Auto pistol", ChooseAutoPistol)
  , ("Blood explosion: shorter cooldown", UpgradeBloodExplosion)
  , ("Close", CloseLootbox)
  ]
menuItems _ Playing = []

isMenuOpen :: GameMode -> Bool
isMenuOpen Playing = False
isMenuOpen _ = True

menuItemY :: Int -> Float
menuItemY index = 35 - fromIntegral index * 64

menuIndexAt :: World -> (Float, Float) -> Maybe Int
menuIndexAt world (mouseX, mouseY) =
  let uiScale = getInterfaceScale world
      x = mouseX / uiScale
      y = mouseY / uiScale
      inside index =
        abs x <= 180 && abs (y - menuItemY index) <= 25
  in findIndex inside [0 .. length (menuItems world $ gameMode world) - 1]

menuOverlay :: World -> Picture
menuOverlay world
  | not (isMenuOpen $ gameMode world) = mempty
  | otherwise =
      let uiScale = getInterfaceScale world
          (width, height) = screenResolution world
          entries = menuItems world $ gameMode world
          background = color (makeColor 0 0 0 0.62) $
            rectangleSolid (fromIntegral width / uiScale) (fromIntegral height / uiScale)
          title = translate (-230) 170 $ scale 0.35 0.35 $ color white $ text (menuTitle world $ gameMode world)
          buttons = pictures $ zipWith drawMenuItem [0..] entries
          hint = translate (-300) (-245) $ scale 0.13 0.13 $ color white $ text (menuHint world $ gameMode world)
      in scale uiScale uiScale $ pictures [background, title, buttons, hint]
  where
    drawMenuItem index (label, _) =
      let y = menuItemY index
          selected = index == menuSelection world
          fill = if selected then makeColor 0.25 0.45 0.65 0.98 else makeColor 0.12 0.15 0.2 0.95
          button = translate 0 y $ color fill $ rectangleSolid 360 50
          caption = translate (-155) (y - 8) $ scale 0.18 0.18 $ color white $ text label
      in pictures [button, caption]

menuTitle :: World -> GameMode -> String
menuTitle _ MainMenu = "HUMAN SURVIVORS"
menuTitle _ Paused = "PAUSED"
menuTitle _ MainMenuSettings = "SETTINGS"
menuTitle _ PauseSettings = "SETTINGS"
menuTitle _ LootboxMenu = "LOOTBOX"
menuTitle _ Playing = ""

menuHint :: World -> GameMode -> String
menuHint _ MainMenu = "W/S or arrows to select  |  Enter to confirm  |  Esc to exit"
menuHint _ Paused = "P to resume"
menuHint _ MainMenuSettings = "Select a frame-rate limit"
menuHint _ PauseSettings = "Select a frame-rate limit"
menuHint _ LootboxMenu = "Choose one reward"
menuHint _ Playing = ""

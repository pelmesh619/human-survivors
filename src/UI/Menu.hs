module UI.Menu where

import Camera
import Control.Monad
import Data.Containers.ListUtils (nubOrd)
import Data.List (elemIndex, findIndex, foldl')
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Enemies.Villager (spawnVillager)
import Graphics.Gloss
import Graphics.Gloss.Interface.IO.Display
import Graphics.Gloss.Interface.IO.Game
import Scenes.LevelFirstScene
import StringUtils
import Types
import VectorMath (zeroVector)
import Weapons.AutoPistol (autoPistolComponent)
import World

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

checkActivitySelections :: World -> IO World
checkActivitySelections world = do
  case worldCurrentActivity world of
    Nothing -> return world
    Just activity -> helper world (activityMenuElements activity)
  where
    helper
      world
      ( acl@ActivityChoiceList
          { activityChoices = choices,
            activityChoiceId = choiceId,
            activityElementIsEnable = isEnable
          }
          : elems
        ) = do
        choices' <- choices world
        let currentChoice = Map.findWithDefault 0 choiceId (worldUiSelections world)
            itemCount = length choices'
            next =
              if itemCount == 0
                then 0
                else (currentChoice + itemCount) `mod` itemCount
        let action = snd $ choices' !! next
        helper (action $ world {worldUiSelections = Map.insert choiceId next (worldUiSelections world)}) elems
    helper world (_ : elems) = helper world elems
    helper world [] = return world

mainMenuActivity :: ActivityMenu
mainMenuActivity =
  ActivityMenu
    { activityMenuTitle = "HUMAN SURVIVORS",
      activityMenuId = "mainMenu",
      activityMenuElements =
        [ ActivityButton
            { activityElementName = \_ -> return "Start new game",
              activityElementIcon = \_ -> return mempty,
              activityElementIsEnable = \_ -> return True,
              activityButtonAction = \w -> return $ startNewGame w
            },
          ActivityButton
            { activityElementName = \_ -> return "Settings",
              activityElementIcon = \_ -> return mempty,
              activityElementIsEnable = \_ -> return True,
              activityButtonAction = \w -> return w {worldCurrentActivity = Just settingsActivity}
            },
          ActivityButton
            { activityElementName = \_ -> return "Quit game",
              activityElementIcon = \_ -> return mempty,
              activityElementIsEnable = \_ -> return True,
              activityButtonAction = \w -> return w {worldExitReason = ExitGame}
            }
        ]
    }

gameOverActivity :: ActivityMenu
gameOverActivity =
  ActivityMenu
    { activityMenuTitle = "GAME OVER",
      activityMenuId = "gameOver",
      activityMenuElements =
        [ ActivityText
            (\w -> return $ "Score: " ++ show (worldScore w) ++ "  |  Enemies defeated: " ++ show (runEnemiesKilled $ worldRunStats w))
            (\_ -> return mempty),
          ActivityText
            (\w -> return $ "Damage taken: " ++ show (round (runDamageTaken $ worldRunStats w) :: Int))
            (\_ -> return mempty),
          ActivityText
            (\w -> return $ "Survived: " ++ show (round (runSurvivalSeconds $ worldRunStats w) :: Int) ++ " seconds")
            (\_ -> return mempty),
          ActivityButton
            { activityElementName = \_ -> return "Retry",
              activityElementIcon = \_ -> return mempty,
              activityElementIsEnable = \_ -> return True,
              activityButtonAction = \w -> return $ startNewGame w
            },
          ActivityButton
            { activityElementName = \_ -> return "Main Menu",
              activityElementIcon = \_ -> return mempty,
              activityElementIsEnable = \_ -> return True,
              activityButtonAction = \w -> return $ openMainMenu w
            }
        ]
    }

startNewGame :: World -> World
startNewGame world =
  let loadedWorld = loadScene world levelFirstScene
      resetWorld =
        loadedWorld
          { worldPlayer =
              (worldPlayer loadedWorld)
                { playerPosition = zeroVector,
                  score = 0
                },
            worldScore = 0,
            worldRunStats = RunStats 0 0 0,
            worldCurrentActivity = Nothing,
            worldInputState = InputState [] [] [] (0, 0),
            worldUiSelections = Map.empty,
            worldActiveContacts = Map.empty,
            gameMode = Playing,
            menuSelection = 0
          }
      healedWorld =
        changeComponentDataByEntity
          resetWorld
          (playerEntityId $ worldPlayer resetWorld)
          HealthData
          (\(HealthData _ total onDeathAction) -> HealthData total total onDeathAction)
      weaponEntity = Entity 10 "PlayerWeapon"
      weaponResetWorld =
        setWeapon (autoPistolComponent weaponEntity 0.5) healedWorld
      spawnEnemy currentWorld index =
        let angle = fromIntegral index * 2 * pi / 200
            radius = 220
         in spawnVillager
              currentWorld
              (Vector2 (radius * cos angle) (radius * sin angle))
   in foldl' spawnEnemy weaponResetWorld [0 .. 199]

setWeapon :: Component -> World -> World
setWeapon weapon world =
  let weaponEntity = componentEntity weapon
      entityData = EntityData weaponEntity [] [weapon]
   in world
        { worldEntityComponents = Map.insert weaponEntity entityData (worldEntityComponents world)
        }

openMainMenu :: World -> World
openMainMenu world =
  let loadedWorld = loadScene world levelFirstScene
   in loadedWorld
        { worldScore = 0,
          worldRunStats = RunStats 0 0 0,
          worldCurrentActivity = Just mainMenuActivity,
          gameMode = CustomMenu,
          menuSelection = 0
        }

pauseMenuActivity :: ActivityMenu
pauseMenuActivity =
  ActivityMenu
    { activityMenuTitle = "Pause",
      activityMenuId = "pauseMenu",
      activityMenuElements =
        [ ActivityButton
            { activityElementName = \_ -> return "Resume",
              activityElementIcon = \_ -> return mempty,
              activityElementIsEnable = \_ -> return True,
              activityButtonAction = \w -> return w {worldCurrentActivity = Nothing, gameMode = Playing}
            },
          ActivityButton
            { activityElementName = \_ -> return "Settings",
              activityElementIcon = \_ -> return mempty,
              activityElementIsEnable = \_ -> return True,
              activityButtonAction = \w -> return w {worldCurrentActivity = Just settingsActivity}
            },
          ActivityButton
            { activityElementName = \_ -> return "To main menu",
              activityElementIcon = \_ -> return mempty,
              activityElementIsEnable = \_ -> return True,
              activityButtonAction = \w -> return w {worldCurrentActivity = Just mainMenuActivity}
            }
        ]
    }

settingsActivity :: ActivityMenu
settingsActivity =
  ActivityMenu
    { activityMenuTitle = "Settings",
      activityMenuId = "settings",
      activityMenuElements =
        [ ActivityChoiceList
            { activityElementName = \_ -> return "Screen Mode",
              activityElementIcon = \_ -> return mempty,
              activityElementIsEnable = \_ -> return True,
              activityChoiceId = "monitorScreenMode",
              activityChoices = \w ->
                return
                  [ ("Window", \w -> w {worldNotConfirmedVideoSettings = (worldNotConfirmedVideoSettings w) {videoScreenMode = WindowedMode}}),
                    ("FullScreen", \w -> w {worldNotConfirmedVideoSettings = (worldNotConfirmedVideoSettings w) {videoScreenMode = FullScreenMode}}),
                    ("BorderlessWindow", \w -> w {worldNotConfirmedVideoSettings = (worldNotConfirmedVideoSettings w) {videoScreenMode = BorderlessWindowMode}})
                  ]
            },
          ActivityChoiceList
            { activityElementName = \_ -> return "Active Monitor",
              activityElementIcon = \_ -> return mempty,
              activityElementIsEnable = \w -> return $ (videoScreenMode $ worldNotConfirmedVideoSettings w) /= WindowedMode,
              activityChoiceId = "monitorNumber",
              activityChoices = \w -> do
                monitors <- getMonitors
                return $ map (\i -> (show i, \w -> w {worldNotConfirmedVideoSettings = (worldNotConfirmedVideoSettings w) {videoSelectedMonitor = i}})) ([0 .. (length monitors - 1)])
            },
          ActivityChoiceList
            { activityElementName = \_ -> return "Resolution",
              activityElementIcon = \_ -> return mempty,
              activityElementIsEnable = \w -> return True,
              activityChoiceId = "monitorResolution",
              activityChoices = \w -> do
                monitorModes <- getDisplayModes $ videoSelectedMonitor $ worldNotConfirmedVideoSettings w
                let resolutions = nubOrd $ map (\m -> (modeWidth m, modeHeight m)) monitorModes
                return $
                  map
                    (\r@(w, h) -> (show w ++ "x" ++ show h, \w -> w {worldNotConfirmedVideoSettings = (worldNotConfirmedVideoSettings w) {videoResolution = r}}))
                    (resolutions)
            },
          ActivityChoiceList
            { activityElementName = \_ -> return "Monitor Refresh Rate",
              activityElementIcon = \_ -> return mempty,
              activityElementIsEnable = \w -> return $ (videoScreenMode $ worldNotConfirmedVideoSettings w) == FullScreenMode,
              activityChoiceId = "monitorRefreshRate",
              activityChoices = \w -> do
                monitorModes <- getDisplayModes $ videoSelectedMonitor $ worldNotConfirmedVideoSettings w
                let resolution = videoResolution $ worldNotConfirmedVideoSettings w
                let refreshRates = nubOrd $ map (\m -> (modeRefreshRate m)) $ filter (\m -> (modeWidth m, modeHeight m) == resolution) monitorModes
                return $
                  map
                    (\r -> (show r ++ " FPS", \w -> w {worldNotConfirmedVideoSettings = (worldNotConfirmedVideoSettings w) {videoRefreshRate = r}}))
                    (refreshRates)
            },
          ActivityButton
            { activityElementName = \_ -> return "Confirm",
              activityElementIcon = \_ -> return mempty,
              activityElementIsEnable = \_ -> return True,
              activityButtonAction = \w -> return w {worldExitReason = RestartWindow, worldVideoSettings = worldNotConfirmedVideoSettings w, worldCurrentActivity = Just mainMenuActivity}
            },
          ActivityButton
            { activityElementName = \_ -> return "Back",
              activityElementIcon = \_ -> return mempty,
              activityElementIsEnable = \_ -> return True,
              activityButtonAction = \w -> return w {worldCurrentActivity = Just mainMenuActivity, worldNotConfirmedVideoSettings = worldVideoSettings w}
            }
        ]
    }

uiSelectionsFromVideoSettings :: VideoSettings -> IO (Map String Int)
uiSelectionsFromVideoSettings vs = do
  monitors <- getMonitors

  let monitorNumber = videoSelectedMonitor vs
  if length monitors == 0 || monitorNumber >= length monitors || monitorNumber < 0
    then return Map.empty
    else do
      displayModes <- getDisplayModes 0
      if length displayModes == 0
        then return Map.empty
        else do
          let resolution = videoResolution vs
              refreshRate = videoRefreshRate vs
              screenMode = videoScreenMode vs
              resolutions = nubOrd $ map (\m -> (modeWidth m, modeHeight m)) displayModes
              refreshRates = nubOrd $ map (\m -> (modeRefreshRate m)) $ filter (\m -> (modeWidth m, modeHeight m) == resolution) displayModes

          let (DisplayMode w h r b) = last displayModes
          return $
            Map.fromList
              [ ("monitorScreenMode", fromEnum $ videoScreenMode vs),
                ("monitorNumber", monitorNumber),
                ("monitorResolution", fromMaybe 0 $ elemIndex resolution resolutions),
                ("monitorRefreshRate", fromMaybe 0 $ elemIndex refreshRate refreshRates)
              ]

menuItems :: World -> GameMode -> [ActivityElement]
menuItems _ MainMenu =
  [ ActivityText (\_ -> return "Start New Game") (\_ -> return mempty),
    ActivityText (\_ -> return "Settings") (\_ -> return mempty)
  ]
menuItems _ Paused =
  [ ActivityText (\_ -> return "Resume") (\_ -> return mempty),
    ActivityText (\_ -> return "Settings") (\_ -> return mempty),
    ActivityText (\_ -> return "Main Menu") (\_ -> return mempty)
  ]
menuItems _ MainMenuSettings = []
menuItems _ PauseSettings = []
menuItems _ LootboxMenu = []
menuItems _ Playing = []
menuItems w CustomMenu =
  case worldCurrentActivity w of
    Nothing -> []
    Just act -> activityMenuElements act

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

menuOverlay :: World -> IO Picture
menuOverlay world
  | not (isMenuOpen $ gameMode world) = return mempty
  | otherwise = do
      let uiScale = getInterfaceScale world
          (width, height) = screenResolution world
          entries = menuItems world $ gameMode world
          background =
            color (makeColor 0 0 0 0.62) $
              rectangleSolid (fromIntegral width / uiScale) (fromIntegral height / uiScale)
          title = translate (-230) 170 $ scale 0.35 0.35 $ color white $ text (menuTitle world $ gameMode world)
      pics <- sequence $ zipWith drawMenuItem [0 ..] entries
      let buttons = pictures pics
          hintY =
            case worldCurrentActivity world of
              Just activity | activityMenuId activity == "gameOver" -> -320
              _ -> -245
          hint = translate (-300) hintY $ scale 0.13 0.13 $ color white $ text (menuHint world $ gameMode world)
      return $ scale uiScale uiScale $ pictures [background, title, buttons, hint]
  where
    drawMenuItem index (ActivityText label _) = do
      label' <- label world
      let y = menuItemY index
          selected = index == menuSelection world
          fill = if selected then makeColor 0.25 0.45 0.65 0.98 else makeColor 0.12 0.15 0.2 0.95
          button = translate 0 y $ color fill $ rectangleSolid 360 50
          caption = translate (-155) (y - 8) $ scale 0.18 0.18 $ color white $ text label'
      return $ pictures [button, caption]
    drawMenuItem index (ActivityButton name _ isEnable _) = do
      label' <- name world
      isEnable' <- isEnable world
      let y = menuItemY index
          selected = index == menuSelection world && isEnable'
          fill =
            if selected
              then makeColor 0.25 0.45 0.65 0.98
              else
                if isEnable'
                  then makeColor 0.12 0.15 0.2 0.95
                  else makeColor 0.1 0.1 0.1 0.98
          button = translate 0 y $ color fill $ rectangleSolid 360 50
      textPicture <- centeredTextIO 0.18 label'
      let caption = translate 0 y $ color white $ textPicture
      return $ pictures [button, caption]
    drawMenuItem index (ActivityChoiceList name _ isEnable choiceId actions) = do
      label' <- name world
      isEnable' <- isEnable world
      let y = menuItemY index
          selected = index == menuSelection world && isEnable'
          fill =
            if selected
              then makeColor 0.25 0.45 0.65 0.98
              else
                if isEnable'
                  then makeColor 0.12 0.15 0.2 0.95
                  else makeColor 0.1 0.1 0.1 0.98
          button = translate 0 y $ color fill $ rectangleSolid 360 50
      actions' <- actions world
      when (length actions' == 0) $ putStrLn "Actions list is empty"
      let chosenIndex = Map.findWithDefault 0 choiceId (worldUiSelections world)
      let chosenIndex' = min (length actions' - 1) $ max 0 chosenIndex
      let (optionLabel, _) = actions' !! chosenIndex'
          caption = translate (-170) (y - 8) $ color white $ scale 0.18 0.18 $ text label'
      caption2 <- rightAlignedTextIO 0.18 optionLabel
      let caption2' = translate 170 (y - 8) $ color white $ caption2
      return $ pictures [button, caption, caption2']

menuTitle :: World -> GameMode -> String
menuTitle _ MainMenu = "HUMAN SURVIVORS"
menuTitle _ Paused = "PAUSED"
menuTitle _ MainMenuSettings = "SETTINGS"
menuTitle _ PauseSettings = "SETTINGS"
menuTitle _ LootboxMenu = "LOOTBOX"
menuTitle _ Playing = ""
menuTitle w CustomMenu =
  case worldCurrentActivity w of
    Nothing -> ""
    Just act -> activityMenuTitle $ act

menuHint :: World -> GameMode -> String
menuHint _ MainMenu = "W/S or arrows to select  |  Enter to confirm  |  Esc to exit"
menuHint _ Paused = "P to resume"
menuHint _ MainMenuSettings = "Select a frame-rate limit"
menuHint _ PauseSettings = "Select a frame-rate limit"
menuHint _ LootboxMenu = "Choose one reward"
menuHint _ Playing = ""
menuHint world CustomMenu =
  case worldCurrentActivity world of
    Just activity
      | activityMenuId activity == "gameOver" -> "Enter to retry  |  Click to select"
    _ -> "custom menu"

{-# LANGUAGE BangPatterns #-}

module Main (main) where

import Camera
import Constants
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (partition, sortOn)
import qualified Data.Map.Strict as Map
import Enemies.Villager
import GHC.Clock (getMonotonicTime)
import Graphics.Gloss
import Graphics.Gloss.Interface.IO.Display
import Graphics.Gloss.Interface.IO.Game
import Input
import Player
import Render
import Scenes.LevelFirstScene
import ScriptHelpers
import SpritePool
import Types
import UI.Menu
import Update
import Utils.Utils
import VectorMath
import Weapons.AutoPistol
import Weapons.Pistol
import World

resolution :: (Int, Int)
resolution = (1280, 720)

maxUpdateTPS :: Int
maxUpdateTPS = 1000

render :: World -> IO Picture
render w = do
  now <- getMonotonicTime
  let fpsRef = (fpsStats $ worldPerformanceStats w)
  fpsData <- readIORef fpsRef
  let elapsed = now - rLastTime fpsData
      newFrames = rFrames fpsData + 1

  -- dynamic lock for TPS helps to balance CPU core between render and update calls
  _ <-
    if elapsed >= fpsDisplayRefreshRate
      then do
        let !realFps = fromIntegral newFrames / elapsed

            !smoothedFps =
              if rCurrent fpsData <= 0
                then realFps
                else rCurrent fpsData * 0.8 + realFps * 0.2

            !targetTPS =
              min
                maxUpdateTPS
                (max 1 (ceiling (smoothedFps * 1.02)))

        writeIORef fpsRef (RenderFPS 0 now smoothedFps)
        writeIORef (lockFpsRef w) targetTPS

        return smoothedFps
      else do
        writeIORef fpsRef (fpsData {rFrames = newFrames})
        return (rCurrent fpsData)

  let cameraPosition = getCameraPosition w
      Just (CameraData filterFunc currentCameraScale) = findComponentDataByEntity w (worldActiveCamera w) CameraData

  let (interfacePicture, gameObjectsPicture) =
        partition isInterface $
          sortOn getRenderLayer $
            filter (not . isNoPicture . componentPicture) $
              filter (shouldItBeRendered filterFunc) $
                (if not $ debugMenu w then findComponentsByComponentData w RenderData else worldComponents_ w)

      cameraRelative = scale currentCameraScale currentCameraScale . translateByVector (negVec cameraPosition)

  gamePicture <-
    (mconcat <$>) $
      sequence $
        (map (\c -> fmap cameraRelative $ (handlePicture (1 / currentCameraScale)) c) $ gameObjectsPicture)
          ++ (map (handlePicture (1 / currentCameraScale)) $ interfacePicture)
  menuOverlayPic <- menuOverlay w
  return $ gamePicture <> gameplayHint w <> lootboxPrompt w <> menuOverlayPic
  where
    handlePicture :: Float -> Component -> IO Picture
    handlePicture _ Component {componentPicture = NoPicture} = return mempty
    handlePicture _ Component {componentPicture = (StaticPicture pic)} = return pic
    handlePicture px Component {componentPicture = DynamicPicture func} = return $ func w px
    handlePicture px Component {componentPicture = DynamicPictureIO func} = func w px
    isNoPicture :: ComponentRenderer -> Bool
    isNoPicture NoPicture = True
    isNoPicture _ = False
    isInterface :: Component -> Bool
    isInterface (Component {componentData = (RenderData _ _ interface)}) = interface
    isInterface _ = False
    getRenderLayer :: Component -> Int
    getRenderLayer (Component {componentData = (RenderData _ z _)}) = z
    getRenderLayer _ = if debugMenu w then 1000 else -1000
    shouldItBeRendered :: LayerFilter -> Component -> Bool
    shouldItBeRendered filterFunc (Component {componentData = (RenderData layer _ _)}) = (runLayerFilter filterFunc) layer
    shouldItBeRendered _ _ = debugMenu w

changeTPS :: Int -> World -> IO ()
changeTPS tps world =
  writeIORef (lockFpsRef world) tps

changeFPS :: Int -> World -> IO ()
changeFPS fps world =
  writeIORef (lockFpsRef2 world) (1 / fromIntegral fps)

changeFPSandTPS :: Int -> World -> IO World
changeFPSandTPS fps world = do
  changeFPS fps world
  changeTPS fps world
  return world

lootboxEntity :: Entity
lootboxEntity = Entity 9 "Lootbox"

playerWeaponEntity :: Entity
playerWeaponEntity = Entity 10 "PlayerWeapon"

isNearLootbox :: World -> Bool
isNearLootbox world =
  case findTransformDataByEntity world lootboxEntity of
    Just (TransformData position _) ->
      distance (playerPosition $ worldPlayer world) position <= 100
    _ -> False

lootboxPrompt :: World -> Picture
lootboxPrompt world
  | gameMode world /= Playing || not (isNearLootbox world) = mempty
  | otherwise =
      let uiScale = getInterfaceScale world
       in scale uiScale uiScale $
            translate (-150) (-250) $
              scale 0.16 0.16 $
                color white $
                  text "Press F to open lootbox"

gameplayHint :: World -> Picture
gameplayHint world
  | gameMode world /= Playing = mempty
  | otherwise =
      let uiScale = getInterfaceScale world
          (width, height) = screenResolution world
          x = negate (fromIntegral width / (2 * uiScale)) + 20
          y = negate (fromIntegral height / (2 * uiScale)) + 20
       in scale uiScale uiScale $
            translate x y $
              scale 0.13 0.13 $
                color white $
                  text "WASD move  |  P pause  |  Q ability  |  F lootbox"

startNewGame :: World -> World
startNewGame world =
  let withoutEnemies =
        foldr (\ed w -> removeEntity w $ entityEntity ed) world (findEntitiesByTag world enemyTag)
      resetWorld =
        withoutEnemies
          { worldPlayer =
              (worldPlayer withoutEnemies)
                { playerPosition = zeroVector,
                  score = 0
                },
            worldScore = 0,
            worldInputState = InputState [] [] [] (0, 0),
            gameMode = Playing,
            menuSelection = 0,
            worldActiveContacts = Map.empty
          }
      healedWorld =
        changeComponentDataByEntity
          resetWorld
          (playerEntityId $ worldPlayer resetWorld)
          HealthData
          (\(HealthData _ total) -> HealthData total total)
      resetWeapon =
        setWeapon (autoPistolComponent playerWeaponEntity 0.5) healedWorld
      resetAbility =
        changeComponentByEntity resetWeapon (playerEntityId $ worldPlayer resetWeapon) ScriptData $ \component ->
          case componentData component of
            ScriptData "" _ script ->
              component
                { componentData = ScriptData "" (cooldownScriptDataConstructor 0 5) script
                }
            _ -> component
      spawnAtIndex currentWorld index =
        let angle = fromIntegral index * 2 * pi / 200
            radius = 220
         in spawnVillager
              currentWorld
              (Vector2 (radius * cos angle) (radius * sin angle))
   in foldl' spawnAtIndex resetAbility [0 .. 199]

setWeapon :: Component -> World -> World
setWeapon weapon world =
  let entity = playerWeaponEntity
      entityData = EntityData entity [] [weapon]
   in world
        { worldEntityComponents = Map.insert entity entityData (worldEntityComponents world)
        }

upgradeBloodExplosion :: World -> World
upgradeBloodExplosion world =
  let owner = playerEntityId $ worldPlayer world
   in changeComponentByEntity world owner ScriptData $ \component ->
        case componentData component of
          sd@(ScriptData name scriptVars script) ->
            if name == "Blood Explosion"
              then
                let (remaining, duration) = cooldownScriptDataExtractor scriptVars
                 in component
                      { componentData = sd {scriptVariables = cooldownScriptDataConstructor remaining (max 1 (duration - 1))}
                      }
              else component
          _ -> component

activateMenuAction :: MenuAction -> World -> IO World
activateMenuAction StartNewGame world =
  return $ startNewGame world
activateMenuAction ResumeGame world =
  return $ world {gameMode = Playing, menuSelection = 0}
activateMenuAction OpenMainSettings world =
  return $ world {gameMode = MainMenuSettings, menuSelection = 0}
activateMenuAction OpenPauseSettings world =
  return $ world {gameMode = PauseSettings, menuSelection = 0}
activateMenuAction BackToMainMenu world =
  return $ world {gameMode = MainMenu, menuSelection = 0}
activateMenuAction BackToPauseMenu world =
  return $ world {gameMode = Paused, menuSelection = 0}
activateMenuAction (SetMenuFps fps) world =
  changeFPSandTPS fps world
activateMenuAction ChoosePistol world =
  return $
    setWeapon
      (pistolComponent playerWeaponEntity 0.35)
      (world {gameMode = Playing, menuSelection = 0})
activateMenuAction ChooseAutoPistol world =
  return $
    setWeapon
      (autoPistolComponent playerWeaponEntity 0.5)
      (world {gameMode = Playing, menuSelection = 0})
activateMenuAction UpgradeBloodExplosion world =
  return $
    (upgradeBloodExplosion world)
      { gameMode = Playing,
        menuSelection = 0
      }
activateMenuAction CloseLootbox world =
  return $ world {gameMode = Playing, menuSelection = 0}

activateSelectedMenuItem :: World -> IO World
activateSelectedMenuItem world =
  case drop (menuSelection world) (menuItems world $ gameMode world) of
    ((ActivityButton _ _ isEnable action) : _) -> do
      isEnable' <- isEnable world
      if isEnable'
        then action world
        else return world
    ((ActivityChoiceList _ _ isEnable choiceId actions) : _) -> do
      isEnable' <- isEnable world
      if isEnable'
        then do
          actions' <- actions world
          let chosenIndex = (min (length actions' - 1) $ max 0 (Map.findWithDefault 0 choiceId $ worldUiSelections world))
          return $ snd (actions' !! chosenIndex) $ world
        else return world
    _ -> return world

handleMenuClick :: (Float, Float) -> World -> IO World
handleMenuClick position world =
  case menuIndexAt world position of
    Just index ->
      case drop index (menuItems world $ gameMode world) of
        ((ActivityButton _ _ isEnable action) : _) -> do
          isEnable' <- isEnable world
          if isEnable'
            then action world
            else return world
        ((ActivityChoiceList _ _ isEnable choiceId actions) : _) -> do
          isEnable' <- isEnable world
          if isEnable'
            then do
              actions' <- actions world
              let chosenIndex = (min (length actions' - 1) $ max 0 (Map.findWithDefault 0 choiceId $ worldUiSelections world))
              return $ snd (actions' !! chosenIndex) $ world
            else return world
        _ -> return world
    Nothing -> return world

moveMenuSelection :: Int -> World -> World
moveMenuSelection amount world =
  let itemCount = length $ menuItems world $ gameMode world
      selection = menuSelection world
      next = if itemCount == 0 then 0 else (selection + amount + itemCount) `mod` itemCount
   in world {menuSelection = next}

moveChoiceSelection :: Int -> World -> IO World
moveChoiceSelection amount world = do
  let selection = menuSelection world
  case worldCurrentActivity world of
    Nothing -> return world
    Just activity -> do
      let element = (activityMenuElements activity) !! selection
      case element of
        ActivityChoiceList
          { activityChoices = choices,
            activityChoiceId = choiceId,
            activityElementIsEnable = isEnable
          } -> do
            isEnable' <- isEnable world
            if isEnable'
              then do
                choices' <- choices world
                let currentChoice = Map.findWithDefault 0 choiceId (worldUiSelections world)
                    itemCount = length choices'
                    next =
                      if itemCount == 0
                        then 0
                        else (currentChoice + amount + itemCount) `mod` itemCount
                checkActivitySelections $ world {worldUiSelections = Map.insert choiceId next (worldUiSelections world)}
              else return world
        _ -> return world

handleEvent :: Event -> World -> IO World
handleEvent (EventKey (Char 'p') Down _ _) world
  | gameMode world /= Playing && gameMode world /= Paused = return world
  | elem (Char 'p') (pressedKeys $ worldInputState world) = return world
  | otherwise =
      let nextMode = case gameMode world of
            Playing -> Paused
            Paused -> Playing
            mode -> mode
       in return $
            ( world
                { gameMode = nextMode,
                  menuSelection = 0
                }
            )
              { worldInputState = addKeyToInputState (Char 'p') (worldInputState world)
              }
handleEvent (EventKey (Char 'p') Up _ _) world =
  let inputState = worldInputState world
   in return $
        world
          { worldInputState =
              inputState
                { pressedKeys = filter (/= Char 'p') (pressedKeys inputState)
                }
          }
handleEvent (EventKey (Char 'f') Down _ _) world
  | gameMode world == Playing && isNearLootbox world =
      return $ world {gameMode = LootboxMenu, menuSelection = 0}
handleEvent (EventKey (Char 'w') Down _ _) world
  | isMenuOpen (gameMode world) = return $ moveMenuSelection (-1) world
handleEvent (EventKey (Char 's') Down _ _) world
  | isMenuOpen (gameMode world) = return $ moveMenuSelection 1 world
handleEvent (EventKey (Char 'a') Down _ _) world
  | isMenuOpen (gameMode world) = do
      newWorld <- moveChoiceSelection (-1) world
      return newWorld
handleEvent (EventKey (Char 'd') Down _ _) world
  | isMenuOpen (gameMode world) = do
      newWorld <- moveChoiceSelection 1 world
      return newWorld
handleEvent (EventKey (SpecialKey KeyUp) Down _ _) world
  | isMenuOpen (gameMode world) = return $ moveMenuSelection (-1) world
handleEvent (EventKey (SpecialKey KeyDown) Down _ _) world
  | isMenuOpen (gameMode world) = return $ moveMenuSelection 1 world
handleEvent (EventKey (SpecialKey KeyEnter) Down _ _) world
  | isMenuOpen (gameMode world) = activateSelectedMenuItem world
handleEvent (EventKey (MouseButton LeftButton) Down _ position) world
  | isMenuOpen (gameMode world) = handleMenuClick position world
handleEvent (EventKey (SpecialKey KeyF1) Down _ _) world = changeFPSandTPS 10 world
handleEvent (EventKey (SpecialKey KeyF2) Down _ _) world = changeFPSandTPS 20 world
handleEvent (EventKey (SpecialKey KeyF3) Down _ _) world = changeFPSandTPS 30 world
handleEvent (EventKey (SpecialKey KeyF4) Down _ _) world = changeFPSandTPS 45 world
handleEvent (EventKey (SpecialKey KeyF5) Down _ _) world = changeFPSandTPS 60 world
handleEvent (EventKey (SpecialKey KeyF6) Down _ _) world = changeFPSandTPS 90 world
handleEvent (EventKey (SpecialKey KeyF7) Down _ _) world = changeFPSandTPS 120 world
handleEvent (EventKey (SpecialKey KeyF8) Down _ _) world = changeFPSandTPS 144 world
handleEvent (EventKey (SpecialKey KeyF9) Down _ _) world = changeFPSandTPS 1000 world
handleEvent (EventKey (SpecialKey KeyEsc) Down _ _) world = return world {gameMode = CustomMenu, worldCurrentActivity = Just pauseMenuActivity}
handleEvent (EventKey (Char '`') Down _ _) world = return world {worldDebugSettings = (worldDebugSettings world) {debugShowFPS = not $ debugShowFPS $ worldDebugSettings world}}
handleEvent (EventKey (Char '=') Down _ _) world = return world {worldDebugSettings = (worldDebugSettings world) {debugShowMenu = not $ debugShowMenu $ worldDebugSettings world}}
handleEvent (EventKey (Char '-') Down _ _) world = return world {worldDebugSettings = (worldDebugSettings world) {debugShowPieChart = not $ debugShowPieChart $ worldDebugSettings world}}
handleEvent (EventKey (Char '0') Down _ _) world = return world {worldDebugSettings = (worldDebugSettings world) {debugShowColliders = not $ debugShowColliders $ worldDebugSettings world}}
handleEvent (EventKey (Char '9') Down _ _) world = return world {worldActiveCamera = (Entity 2 "Camera")}
handleEvent (EventKey (Char '8') Down _ _) world = return world {worldActiveCamera = (Entity 11 "Camera 2")}
handleEvent (EventKey key Down _ _) w =
  if gameMode w /= Playing
    then return w
    else
      let wis = worldInputState w
       in return $ w {worldInputState = addKeyToInputState key wis}
handleEvent (EventKey key Up _ _) w =
  let wis = worldInputState w
      newWis = case key of
        MouseButton WheelUp -> removeKeyOnNextFrameFromInputState key wis
        MouseButton WheelDown -> removeKeyOnNextFrameFromInputState key wis
        _ -> removeKeyFromInputState key wis
   in return $ w {worldInputState = newWis}
handleEvent (EventMotion mouse) w
  | isMenuOpen (gameMode w) =
      let selection = maybe (menuSelection w) id (menuIndexAt w mouse)
          wis = worldInputState w
       in return $
            w
              { worldInputState = wis {inputStateMouse = mouse},
                menuSelection = selection
              }
  | otherwise =
      let wis = worldInputState w
       in return $ w {worldInputState = wis {inputStateMouse = mouse}}
handleEvent (EventResize newResolution) w = return $ w {screenResolution = newResolution}

addKeyToInputState :: Key -> InputState -> InputState
addKeyToInputState key inputState =
  if elem key (pressedKeys inputState)
    then inputState
    else inputState {pressedKeys = key : (pressedKeys inputState)}

removeKeyFromInputState :: Key -> InputState -> InputState
removeKeyFromInputState key inputState =
  if elem key (keysToRemove inputState)
    then inputState
    else inputState {keysToRemove = key : (keysToRemove inputState)}

removeKeyOnNextFrameFromInputState :: Key -> InputState -> InputState
removeKeyOnNextFrameFromInputState key inputState =
  if elem key (keysToRemoveOnNextFrame inputState)
    then inputState
    else inputState {keysToRemoveOnNextFrame = key : (keysToRemoveOnNextFrame inputState)}

handleInput :: Float -> World -> World
handleInput dt w =
  let newW = w {worldInputState = updateInputState $ worldInputState w}
      inputAction = processInputState (worldInputState newW)
   in newW {worldPlayer = movePlayer (inputActionMovement inputAction `mulVec` (playerSpeed * dt)) (worldPlayer newW)}

updateWorld :: Float -> World -> IO World
updateWorld dt w = do
  if worldExitReason w /= NoWorldExit
    then exitPlay >> return w
    else do
      let !dt' = min dt 0.25
      (w', stats) <- oldUpdateWorld dt' w
      now <- getMonotonicTime

      let wps = worldPerformanceStats w'
          !elapsed = now - tpsLastTime wps
          (frames', lastTime', display', stats') =
            if elapsed >= fpsDisplayRefreshRate
              then (0, now, fromIntegral (tpsFrames wps) / elapsed, stats)
              else (tpsFrames wps, tpsLastTime wps, tpsDisplay wps, updateStats wps)

      return $
        w'
          { timePassed = timePassed w + realToFrac dt',
            worldPerformanceStats =
              (worldPerformanceStats w')
                { tpsFrames = frames' + 1,
                  tpsLastTime = lastTime',
                  tpsDisplay = display',
                  updateStats = stats'
                }
          }

oldUpdateWorld :: Float -> World -> IO (World, UpdatePerformanceStats)
oldUpdateWorld dt w = do
  (w1, s1) <- timeWorld "update input      " $ return $ handleInput dt w

  (w2, s2) <-
    if gameMode w1 == Playing
      then timeWorld "update AI         " $ updateAISystem dt w1
      else return (w1, 0)
  (w3, s3) <-
    if gameMode w2 == Playing
      then timeWorld "update movement   " $ updateMovementSystem dt w2
      else return (w2, 0)
  (w4, s4) <-
    if gameMode w3 == Playing
      then timeWorld "update collisions " $ updateCollisionSystem dt w3
      else return (w3, 0)
  (w5, s5) <-
    if gameMode w4 == Playing
      then timeWorld "update lifetime   " $ updateLifetimeSystem dt w4
      else return (w4, 0)
  (w', scriptEvents, s6) <- timeWorldWithSmth "update scripts    " $ updateScripts dt w5

  (newW', events', s7) <- timeWorldWithSmth "rest update       " $ do
    let (newEntities, events) =
          unzipMap $
            Map.mapWithKey
              ( \(Entity _ name) ed ->
                  if elem name ["Player", "Wall", "UI", "Camera", "Camera 2"]
                    then
                      let compsAndEvents =
                            map
                              (\comp -> (componentUpdate comp) dt comp w')
                              $ entityComponents ed ::
                              [(Component, [WorldEvent])]
                       in (ed {entityComponents = map fst compsAndEvents}, mconcat $ map snd compsAndEvents) :: (EntityData, [WorldEvent])
                    else (ed, []) :: (EntityData, [WorldEvent])
              )
              (worldEntityComponents w')
        newW = w' {worldEntityComponents = newEntities}

    let events' = scriptEvents ++ (mconcat $ Map.elems events) :: [WorldEvent]

    return $
      ( foldr
          ( \event world ->
              case event of
                DestroyEntity entity -> world {worldEntityComponents = Map.delete entity $ worldEntityComponents world}
                _ -> world
          )
          newW
          events',
        events'
      )

  (newW'', s8) <- timeWorld "handle events     " $ handleWorldEvents (return newW') (filter (not . isDestroyEntity) events')

  return (newW'', UpdatePerformanceStats s1 s2 s3 s4 s5 s6 s7 s8)
  where
    isManaged Component {componentData = TransformData _ _} = True
    isManaged Component {componentData = LifetimeData _} = True
    isManaged Component {componentData = ColliderData _ _} = True
    isManaged Component {componentData = AIData _ _} = True
    isManaged Component {componentData = ScriptData _ _ _} = True
    isManaged _ = False
    isDestroyEntity (DestroyEntity _) = True
    isDestroyEntity _ = False

updateMovementSystem :: Float -> World -> IO World
updateMovementSystem dt w =
  return $ w {worldEntityComponents = Map.map (\ed -> ed {entityComponents = map move $ entityComponents ed}) (worldEntityComponents w)}
  where
    move comp =
      case componentData comp of
        TransformData pos vel ->
          comp
            { componentData =
                TransformData (pos `addVec` (vel `mulVec` dt)) vel
            }
        _ -> comp

updateScripts :: Float -> World -> IO (World, [WorldEvent])
updateScripts dt w = do
  let entitiesAndEvents = Map.map (\ed -> update ed (entityComponents ed) []) (worldEntityComponents w)
      (entities, events) = unzipMap entitiesAndEvents
  return (w {worldEntityComponents = entities}, mconcat $ Map.elems events)
  where
    update entityData [] worldEventsAcc = (entityData, worldEventsAcc)
    update entityData (comp : comps) worldEventsAcc =
      case componentData comp of
        ScriptData _ _ (ComponentScript func) ->
          let (newEntityData, worldEvents) = func dt comp entityData w
           in update newEntityData comps (worldEventsAcc ++ worldEvents)
        _ -> update entityData comps worldEventsAcc

main :: IO ()
main = do
  startTime <- getMonotonicTime
  fpsRef <- newIORef (RenderFPS 0 startTime 0)

  lockFps <- newIORef 144
  lockFps2 <- newIORef (1 / 144)

  spritePool <- loadSprites

  let cameraEntity = Entity 2 "Camera"
      playerEntity = Entity 1 "Player"
      initialWorld =
        loadScene
          ( initWorldWithComponents
              Player {playerPosition = Vector2 0 0, score = 0, playerEntityId = playerEntity, playerDirection = 1}
              []
              cameraEntity
              resolution
              lockFps
              lockFps2
              fpsRef
          )
          levelFirstScene

  let spawnAtIndex currentWorld index =
        let angle = fromIntegral index * 2 * pi / 200
            radius = 220
         in spawnVillager
              currentWorld
              (Vector2 (radius * cos angle) (radius * sin angle))
      initialWorld' = foldl' spawnAtIndex initialWorld [0 .. 199]

  let initialWorld' =
        foldr
          (\_ w -> spawnVillager w (Vector2 0 0))
          initialWorld
          [1 .. 200]

  monitors <- getMonitors

  mapM_ print monitors

  modes' <- getDisplayModes 0

  mapM_ print modes'

  videoSettings <- defaultVideoSettings

  putStrLn (show videoSettings)

  uiSelections <- uiSelectionsFromVideoSettings videoSettings

  newWorld <-
    runGame
      initialWorld'
        { timePassed = startTime,
          worldSpritePool = spritePool,
          worldDebugSettings = (worldDebugSettings initialWorld') {debugShowFPS = True, debugShowMenu = True},
          gameMode = CustomMenu,
          worldVideoSettings = videoSettings,
          worldNotConfirmedVideoSettings = videoSettings,
          worldCurrentActivity = Just mainMenuActivity,
          worldUiSelections = uiSelections
        }

  putStrLn (show $ worldScore newWorld)

runGame :: World -> IO World
runGame world = do
  let videoSettings = worldVideoSettings world
  let displayMode = case videoScreenMode videoSettings of
        WindowedMode ->
          InWindow
            gameWindowTitle
            (videoResolution videoSettings)
            (100, 100)
        FullScreenMode ->
          FullScreenAdvanced
            gameWindowTitle
            (videoSelectedMonitor videoSettings)
            (videoResolution videoSettings)
            (videoRefreshRate videoSettings)
        BorderlessWindowMode ->
          BorderlessWindow
            gameWindowTitle
            (videoSelectedMonitor videoSettings)
            (videoResolution videoSettings)
            (0, 0)

  putStrLn (show videoSettings)

  newWorld <-
    playWithResultIO
      displayMode
      backgroundColor
      (lockFpsRef world)
      (lockFpsRef2 world)
      world
      render
      handleEvent
      updateWorld

  putStrLn (show $ worldVideoSettings newWorld)

  putStrLn (show $ worldScore newWorld)

  case worldExitReason newWorld of
    ExitGame -> return $ newWorld {worldExitReason = NoWorldExit}
    RestartWindow -> runGame $ newWorld {worldExitReason = NoWorldExit}
    NoWorldExit -> return $ newWorld {worldExitReason = NoWorldExit}

{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Data.Fixed (mod')
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List (partition, sortOn, find)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map

import GHC.Clock (getMonotonicTime)

import System.Random (randomIO, randomRIO)

import Graphics.Gloss
import Graphics.Gloss.Interface.IO.Game
import Graphics.Gloss.Interface.IO.Display

import Input
import Types
import Player
import Render
import Constants
import CircleCollider
import ComponentUtils
import Camera
import Transform
import World
import VectorMath
import StringUtils
import Enemies.Villager
import Abilities.BloodExplosion
import Update
import UI.Cooldown
import UI.HealthBar
import Utils.Utils
import Weapons.AutoPistol
import Weapons.Pistol
import SpritePool
import UI.Menu

resolution :: (Int, Int)
resolution = (1280, 720)


targetRenderComponent :: Entity -> Component
targetRenderComponent entity = Component
  { componentEntity = entity
  , componentData = RenderData "Wall" 0 False
  , componentPicture = NoPicture
  , componentUpdate = 
    (\_ comp w -> 
      let Just (TransformData pos _) = findTransformDataByEntity w entity
      in (comp { componentPicture = StaticPicture $ translateByVector pos $ color rose $ rectangleSolid 60 20 }, [])
    )
  }

targetMovementComponent :: Entity -> Position -> Velocity -> Component
targetMovementComponent entity position velocity = Component
  { componentEntity = entity
  , componentData = TransformData position velocity
  , componentPicture = NoPicture
  , componentUpdate = 
    (\dt comp w -> 
      let TransformData pos@(Vector2 x y) vel@(Vector2 vx vy) = componentData comp
          (nx, nvx)
            | x > 250  = (250, -abs vx)
            | x < -250 = (-250, abs vx)
            | otherwise = (x, vx)
          (ny, nvy)
            | y > 250  = (250, -abs vy)
            | y < -250 = (-250, abs vy)
            | otherwise = (y, vy)

          newComp = comp { componentData = TransformData (Vector2 nx ny) (Vector2 nvx nvy) }
      in (newComp, [])
    )
  }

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
  currentFps <- if elapsed >= fpsDisplayRefreshRate
    then do
      let !realFps = fromIntegral newFrames / elapsed

          !smoothedFps =
            if rCurrent fpsData <= 0
              then realFps
              else rCurrent fpsData * 0.8 + realFps * 0.2

          !targetTPS =
            min maxUpdateTPS
              (max 1 (ceiling (smoothedFps * 1.02)))

      writeIORef fpsRef (RenderFPS 0 now smoothedFps)
      writeIORef (lockFpsRef w) targetTPS

      return smoothedFps
    else do
      writeIORef fpsRef (fpsData { rFrames = newFrames })
      return (rCurrent fpsData)

  let cameraPosition = getCameraPosition w
      Just (CameraData filterFunc currentCameraScale) = findComponentDataByEntity w (activeCamera w) CameraData

  let (interfacePicture, gameObjectsPicture) = 
        partition isInterface $
        sortOn getRenderLayer $
        filter (not . isNoPicture . componentPicture) $
        filter (shouldItBeRendered filterFunc) $
        (if not $ debugMenu w then findComponentsByComponentData w RenderData else worldComponents_ w)

      cameraRelative = scale currentCameraScale currentCameraScale . translateByVector (negVec cameraPosition)

  gamePicture <- (mconcat <$>) $ sequence $
    (map (\c -> fmap cameraRelative $ (handlePicture (1 / currentCameraScale)) c) $ gameObjectsPicture)
    ++ (map (handlePicture  (1 / currentCameraScale)) $ interfacePicture)
  menuOverlayPic <- menuOverlay w
  return $ gamePicture <> gameplayHint w <> lootboxPrompt w <> menuOverlayPic

  where
    handlePicture :: Float -> Component -> IO Picture
    handlePicture _ Component { componentPicture = NoPicture } = return mempty
    handlePicture _ Component { componentPicture = (StaticPicture pic) } = return pic
    handlePicture px Component { componentPicture = DynamicPicture func } = return $ func w px
    handlePicture px Component { componentPicture = DynamicPictureIO func } = func w px
    isNoPicture :: ComponentRenderer -> Bool
    isNoPicture NoPicture = True
    isNoPicture _ = False
    isInterface :: Component -> Bool
    isInterface (Component { componentData = (RenderData _ _ interface) }) = interface
    isInterface _ = False
    getRenderLayer :: Component -> Int
    getRenderLayer (Component { componentData = (RenderData _ z _) }) = z
    getRenderLayer _ = if debugMenu w then 1000 else -1000
    shouldItBeRendered :: LayerFilter -> Component -> Bool
    shouldItBeRendered filterFunc (Component { componentData = (RenderData layer _ _) }) = (runLayerFilter filterFunc) layer
    shouldItBeRendered _ _ = debugMenu w

spawnVillagerButtonComponent :: Entity -> Component
spawnVillagerButtonComponent entity = Component
  { componentEntity = entity
  , componentData = CooldownData 0.1 0
  , componentPicture = NoPicture
  , componentUpdate = updateSpawnVillagerButtonComponent
  }

updateSpawnVillagerButtonComponent dt comp w =
  let (CooldownData duration cooldown) = componentData comp
      isShot = inputActionRightButton $ processInputState $ worldInputState w
  in 
    (comp { componentData = CooldownData duration (if cooldown > 0 then cooldown - dt else if isShot then duration else 0) }
    , if cooldown <= 0 && isShot then [ CustomAction (\w -> spawnVillager w (getMousePositionInWorld w)) ] else []
    )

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
      distance (playerPosition $ player world) position <= 100
    _ -> False

lootboxRenderComponent :: Entity -> Component
lootboxRenderComponent entity = Component
  { componentEntity = entity
  , componentData = RenderData "Object" 1 False
  , componentPicture = DynamicPicture $ \world _ ->
      case findTransformDataByEntity world entity of
        Just (TransformData position _) ->
          translateByVector position $ Pictures
            [ color (makeColor 0.4 0.2 0.08 1) $ rectangleSolid 40 34
            , color (makeColor 0.8 0.55 0.2 1) $ rectangleSolid 8 38
            , translate 0 8 $ color (makeColor 0.95 0.75 0.3 1) $ rectangleSolid 14 10
            ]
        _ -> mempty
  , componentUpdate = componentNothingUpdate
  }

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
          { player = (player withoutEnemies)
              { playerPosition = zeroVector
              , score = 0
              }
          , worldScore = 0
          , worldInputState = InputState [] [] [] (0, 0)
          , gameMode = Playing
          , menuSelection = 0
          }
      healedWorld =
        changeComponentDataByEntity resetWorld (playerEntityId $ player resetWorld)
          HealthData (\(HealthData _ total) -> HealthData total total)
      resetWeapon =
        setWeapon (autoPistolComponent playerWeaponEntity 0.5) healedWorld
      resetAbility =
        changeComponentByEntity resetWeapon (playerEntityId $ player resetWeapon) ScriptData $ \component ->
          case componentData component of
            ScriptData _ script ->
              component
                { componentData = ScriptData (CooldownData 5 0) script }
            _ -> component
      spawnAtIndex currentWorld index =
        let angle = fromIntegral index * 2 * pi / 200
            radius = 220
        in spawnVillager currentWorld
             (Vector2 (radius * cos angle) (radius * sin angle))
  in foldl' spawnAtIndex resetAbility [0..199]

setWeapon :: Component -> World -> World
setWeapon weapon world =
  let entity = playerWeaponEntity
      entityData = EntityData entity [] [weapon]
  in world
      { worldEntityComponents = Map.insert entity entityData (worldEntityComponents world) }

upgradeBloodExplosion :: World -> World
upgradeBloodExplosion world =
  let owner = playerEntityId $ player world
  in changeComponentByEntity world owner ScriptData $ \component ->
      case componentData component of
        ScriptData (CooldownData duration remaining) script ->
          component
            { componentData =
                ScriptData (CooldownData (max 1 (duration - 1)) remaining) script
            }
        _ -> component

activateMenuAction :: MenuAction -> World -> IO World
activateMenuAction StartNewGame world =
  return $ startNewGame world
activateMenuAction ResumeGame world =
  return $ world { gameMode = Playing, menuSelection = 0 }
activateMenuAction OpenMainSettings world =
  return $ world { gameMode = MainMenuSettings, menuSelection = 0 }
activateMenuAction OpenPauseSettings world =
  return $ world { gameMode = PauseSettings, menuSelection = 0 }
activateMenuAction BackToMainMenu world =
  return $ world { gameMode = MainMenu, menuSelection = 0 }
activateMenuAction BackToPauseMenu world =
  return $ world { gameMode = Paused, menuSelection = 0 }
activateMenuAction (SetMenuFps fps) world =
  changeFPSandTPS fps world
activateMenuAction ChoosePistol world =
  return $ setWeapon (pistolComponent playerWeaponEntity 0.35)
    (world { gameMode = Playing, menuSelection = 0 })
activateMenuAction ChooseAutoPistol world =
  return $ setWeapon (autoPistolComponent playerWeaponEntity 0.5)
    (world { gameMode = Playing, menuSelection = 0 })
activateMenuAction UpgradeBloodExplosion world =
  return $ (upgradeBloodExplosion world)
    { gameMode = Playing, menuSelection = 0 }
activateMenuAction CloseLootbox world =
  return $ world { gameMode = Playing, menuSelection = 0 }

activateSelectedMenuItem :: World -> IO World
activateSelectedMenuItem world =
  case drop (menuSelection world) (menuItems world $ gameMode world) of
    ((ActivityButton _ _ isEnable action):_) -> do
      isEnable' <- isEnable world
      if isEnable'
      then action world
      else return world
    ((ActivityChoiceList _ _ isEnable choiceId actions):_) -> do
      isEnable' <- isEnable world
      if isEnable'
      then do
        actions' <- actions world
        let chosenIndex = (min (length actions') $ max 0 (Map.findWithDefault 0 choiceId $ worldUiSelections world))
        return $ snd (actions' !! chosenIndex) $ world
      else return world
    _ -> return world

handleMenuClick :: (Float, Float) -> World -> IO World
handleMenuClick position world =
  case menuIndexAt world position of
    Just index ->
      case drop index (menuItems world $ gameMode world) of
        ((ActivityButton _ _ isEnable action):_) -> do
          isEnable' <- isEnable world
          if isEnable'
          then action world
          else return world
        ((ActivityChoiceList _ _ isEnable choiceId actions):_) -> do
          isEnable' <- isEnable world
          if isEnable'
          then do
            actions' <- actions world
            let chosenIndex = (min (length actions') $ max 0 (Map.findWithDefault 0 choiceId $ worldUiSelections world))
            return $ snd (actions' !! chosenIndex) $ world
          else return world
        _ -> return world
        [] -> return world
    Nothing -> return world

moveMenuSelection :: Int -> World -> World
moveMenuSelection amount world =
  let itemCount = length $ menuItems world $ gameMode world
      selection = menuSelection world
      next = if itemCount == 0 then 0 else (selection + amount + itemCount) `mod` itemCount
  in world { menuSelection = next }

handleEvent :: Event -> World -> IO World
handleEvent (EventKey (Char 'p') Down _ _) world
  | gameMode world /= Playing && gameMode world /= Paused = return world
  | elem (Char 'p') (pressedKeys $ worldInputState world) = return world
  | otherwise =
      let nextMode = case gameMode world of
            Playing -> Paused
            Paused -> Playing
            mode -> mode
      in return $ (world
          { gameMode = nextMode
          , menuSelection = 0
          })
          { worldInputState = addKeyToInputState (Char 'p') (worldInputState world) }
handleEvent (EventKey (Char 'p') Up _ _) world =
  let inputState = worldInputState world
  in return $ world
      { worldInputState = inputState
          { pressedKeys = filter (/= Char 'p') (pressedKeys inputState) }
      }
handleEvent (EventKey (Char 'f') Down _ _) world
  | gameMode world == Playing && isNearLootbox world =
      return $ world { gameMode = LootboxMenu, menuSelection = 0 }
handleEvent (EventKey (Char 'w') Down _ _) world
  | isMenuOpen (gameMode world) = return $ moveMenuSelection (-1) world
handleEvent (EventKey (Char 's') Down _ _) world
  | isMenuOpen (gameMode world) = return $ moveMenuSelection 1 world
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
handleEvent (EventKey (SpecialKey KeyEsc) Down _ _) world = return world { gameMode = CustomMenu, worldCurrentActivity = Just pauseMenuActivity }
handleEvent (EventKey (Char '`') Down _ _) world = return world { worldDebugSettings = (worldDebugSettings world) { debugShowFPS = not $ debugShowFPS $ worldDebugSettings world } }
handleEvent (EventKey (Char '=') Down _ _) world = return world { worldDebugSettings = (worldDebugSettings world) { debugShowMenu = not $ debugShowMenu $ worldDebugSettings world } }
handleEvent (EventKey (Char '-') Down _ _) world = return world { worldDebugSettings = (worldDebugSettings world) { debugShowPieChart = not $ debugShowPieChart $ worldDebugSettings world } }
handleEvent (EventKey (Char '0') Down _ _) world = return world { worldDebugSettings = (worldDebugSettings world) { debugShowColliders = not $ debugShowColliders $ worldDebugSettings world } }
handleEvent (EventKey (Char '9') Down _ _) world = return world { activeCamera = (Entity 2 "Camera") }
handleEvent (EventKey (Char '8') Down _ _) world = return world { activeCamera = (Entity 11 "Camera 2") }
handleEvent ev@(EventKey key Down _ _) w =
  if gameMode w /= Playing
    then return w
    else
      let wis = worldInputState w
      in return $ w { worldInputState = addKeyToInputState key wis }
handleEvent ev@(EventKey key Up _ _) w =
  let wis = worldInputState w
      newWis = case key of
        MouseButton WheelUp   -> removeKeyOnNextFrameFromInputState key wis
        MouseButton WheelDown -> removeKeyOnNextFrameFromInputState key wis
        _                     -> removeKeyFromInputState key wis
  in return $ w { worldInputState = newWis }
handleEvent (EventMotion mouse) w
  | isMenuOpen (gameMode w) =
      let selection = maybe (menuSelection w) id (menuIndexAt w mouse)
          wis = worldInputState w
      in return $ w
          { worldInputState = wis { inputStateMouse = mouse }
          , menuSelection = selection
          }
  | otherwise =
      let wis = worldInputState w
      in return $ w { worldInputState = wis { inputStateMouse = mouse } }
handleEvent (EventResize resolution) w = return $ w { screenResolution = resolution }
handleEvent _ w = return $ w

addKeyToInputState :: Key -> InputState -> InputState
addKeyToInputState key inputState =
  if elem key (pressedKeys inputState)
    then inputState
    else inputState { pressedKeys = key : (pressedKeys inputState) }

removeKeyFromInputState :: Key -> InputState -> InputState
removeKeyFromInputState key inputState = 
  if elem key (keysToRemove inputState)
    then inputState
    else inputState { keysToRemove = key : (keysToRemove inputState) }

removeKeyOnNextFrameFromInputState :: Key -> InputState -> InputState
removeKeyOnNextFrameFromInputState key inputState = 
  if elem key (keysToRemoveOnNextFrame inputState)
    then inputState
    else inputState { keysToRemoveOnNextFrame = key : (keysToRemoveOnNextFrame inputState) }

handleInput dt w = 
  let newW = w { worldInputState = updateInputState $ worldInputState w }
      inputAction = processInputState (worldInputState newW)
  in newW { player = movePlayer (inputActionMovement inputAction `mulVec` (playerSpeed * dt)) (player newW) }



updateWorld :: Float -> World -> IO World
updateWorld dt w = do
  let !dt' = min dt 0.25
  (w', stats) <- oldUpdateWorld dt' w
  now <- getMonotonicTime

  let wps = worldPerformanceStats w'
      !elapsed = now - tpsLastTime wps
      (frames', lastTime', display', stats') =
        if elapsed >= fpsDisplayRefreshRate
          then (0, now, fromIntegral (tpsFrames wps) / elapsed, stats)
          else (tpsFrames wps, tpsLastTime wps, tpsDisplay wps, updateStats wps)

  return $ w'
    { timePassed = timePassed w + realToFrac dt'
    , worldPerformanceStats = (worldPerformanceStats w')
      { tpsFrames = frames' + 1
      , tpsLastTime = lastTime'
      , tpsDisplay = display'
      , updateStats = stats'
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
    let (newEntities, events) = unzipMap
          $ Map.mapWithKey
            (\(Entity _ name) ed ->
              if elem name ["Player", "Wall", "Debug Menu", "Camera", "Camera 2"]
                then
                  let compsAndEvents = map (
                        \comp -> (componentUpdate comp) dt comp w'
                        ) $ entityComponents ed :: [(Component, [WorldEvent])]
                  in (ed { entityComponents = map fst compsAndEvents }, mconcat $ map snd compsAndEvents) :: (EntityData, [WorldEvent])
                else (ed, []) :: (EntityData, [WorldEvent])
            )
            (worldEntityComponents w')
        newW = w' { worldEntityComponents = newEntities }

    let events' = scriptEvents ++ (mconcat $ Map.elems events) :: [WorldEvent]
    
    return $ (foldr (\event w ->
          case event of 
            DestroyEntity entity -> w { worldEntityComponents = Map.delete entity $ worldEntityComponents w }
            _ -> w ) newW events', events')

  (newW'', s8) <- timeWorld "handle events     " $ handleWorldEvents (return newW') (filter (not . isDestroyEntity) events')

  return (newW'', UpdatePerformanceStats s1 s2 s3 s4 s5 s6 s7 s8)

  where
    isTransform = hasComponentData TransformData
    isManaged Component{ componentData = TransformData _ _ } = True
    isManaged Component{ componentData = LifetimeData _ } = True
    isManaged Component{ componentData = ColliderData _ _ } = True
    isManaged Component{ componentData = AIData _ _ } = True
    isManaged Component{ componentData = ScriptData _ _ } = True
    isManaged _ = False
    isDestroyEntity (DestroyEntity _) = True
    isDestroyEntity _ = False


updateMovementSystem :: Float -> World -> IO World
updateMovementSystem dt w =
  return $ w { worldEntityComponents = Map.map (\ed -> ed { entityComponents = map move $ entityComponents ed }) (worldEntityComponents w) }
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
  return (w { worldEntityComponents = entities }, mconcat $ Map.elems events) 
  where
    update entityData [] worldEventsAcc = (entityData, worldEventsAcc)
    update entityData (comp:comps) worldEventsAcc =
      case componentData comp of
        ScriptData _ (ComponentScript func) ->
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
      playerEntity = Entity 3 "Player"
      uiEntity = Entity 1 "UI"
      initialWorld = initWorldWithComponents
        Player { playerPosition = Vector2 0 0, score = 0, playerEntityId = playerEntity, playerDirection = 1 }
        [ Component
          uiEntity
          (RenderData "UI" 100 True)
          (DynamicPictureIO (\w _ -> do
              displayText <- rightAlignedTextIO 0.2 ("Score: " ++ show (worldScore w))
              return $ translateByVector (screenTopRightCorner w `addVec` (Vector2 (-30) (-40))) $ color white $ displayText))
          componentNothingUpdate
        , gridRenderComponent (Entity 4 "Grid")
        , pistolComponent (Entity 3 "Player") 0.5
        -- , tpsCounterRenderComponent (Entity 5 "FPS Counter") "1" 0 fpsDisplayRefreshRate 0
        , displayDebugRenderComponent (Entity (-1) "Debug Menu")
        , targetMovementComponent (Entity 8 "Wall") (Vector2 0 150) (Vector2 70 150)
        , targetRenderComponent (Entity 8 "Wall")
        , rectangleColliderComponent (Entity 8 "Wall") 60 20 zeroVector
        , targetMovementComponent (Entity 6 "Wall") (Vector2 0 150) (Vector2 150 0)
        , targetRenderComponent (Entity 6 "Wall")
        , rectangleColliderComponent (Entity 6 "Wall") 60 20 zeroVector
        , targetMovementComponent (Entity 7 "Wall") (Vector2 0 150) (Vector2 150 70)
        , targetRenderComponent (Entity 7 "Wall")
        , rectangleColliderComponent (Entity 7 "Wall") 60 20 zeroVector
        , transformComponent lootboxEntity (Vector2 0 100) zeroVector
        , lootboxRenderComponent lootboxEntity
        , spawnVillagerButtonComponent playerEntity
        , bloodExplosionComponent playerEntity
        , cooldownUIComponent
          uiEntity
          playerEntity
          "BloodExplosion"
          "Q"
          (Vector2 (-100) (-280))
        , healthBarUIComponent uiEntity playerEntity
        ]
        cameraEntity
        resolution
        lockFps
        lockFps2
        fpsRef

  let spawnAtIndex currentWorld index =
        let angle = fromIntegral index * 2 * pi / 200
            radius = 220
        in spawnVillager currentWorld
             (Vector2 (radius * cos angle) (radius * sin angle))
      initialWorld' = foldl' spawnAtIndex initialWorld [0..199]

  let initialWorld' =
        foldr
        (\_ w -> spawnVillager w (Vector2 0 0))
        (addEntities initialWorld [playerEntityData playerEntity, cameraEntityData cameraEntity playerEntity, cameraEntityData (Entity 11 "Camera 2") (Entity 8 "Wall")])
        [1..200]

  monitors <- getMonitors

  mapM_ print monitors

  modes' <- getDisplayModes 0

  mapM_ print modes'

  videoSettings <- defaultVideoSettings

  uiSelections <- uiSelectionsFromVideoSettings videoSettings

  newWorld <- runGame
    initialWorld'
      { timePassed = startTime
      , worldSpritePool = spritePool
      , worldDebugSettings = (worldDebugSettings initialWorld') { debugShowFPS = True, debugShowMenu = True }
      , gameMode = CustomMenu
      , worldVideoSettings = videoSettings
      , worldNotConfirmedVideoSettings = videoSettings
      , worldCurrentActivity = Just mainMenuActivity
      , worldUiSelections = uiSelections
      }

  putStrLn (show $ worldScore newWorld)


runGame :: World -> IO World
runGame world = do
  let videoSettings = worldVideoSettings world
  let display = case videoScreenMode videoSettings of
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


  playWithResultIO
    display
    backgroundColor
    (lockFpsRef world)
    (lockFpsRef2 world)
    world
    render
    handleEvent
    updateWorld

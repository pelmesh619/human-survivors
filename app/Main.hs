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
import SpritePool

resolution :: (Int, Int)
resolution = (1280, 720)

playerTransformComponent :: Entity -> Position -> Velocity -> Component
playerTransformComponent entity pos vel = Component
  { componentEntity = entity
  , componentData = TransformData pos vel
  , componentPicture = NoPicture
  , componentUpdate = \dt comp w -> (comp { componentData = TransformData (playerPosition $ player w) vel }, [])
  }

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
          (Vector2 nx ny) = pos `addVec` (vel `mulVec` dt)
          (nx', nvx)
            | nx > 250  = (250, -abs vx)
            | nx < -250 = (-250, abs vx)
            | otherwise = (nx, vx)
          (ny', nvy)
            | ny > 250  = (250, -abs vy)
            | ny < -250 = (-250, abs vy)
            | otherwise = (ny, vy)
  
          (Vector2 px py) = playerPosition $ player w
          hit = abs (px - nx') < 40 && abs (py - ny') < 20
          newWorldScore = worldScore w + if hit then 1 else 0
          newPlayerPosition = if hit then (Vector2 0 (-150)) else (Vector2 px py)
          newComp = comp { componentData = TransformData (Vector2 nx' ny') (Vector2 nvx nvy) }
      in if hit then (
        newComp, 
        [CustomAction (\w -> w { worldScore = newWorldScore, player = (player w) { playerPosition = newPlayerPosition } })]
      ) else (newComp, [])
    )
  }

maxUpdateTPS :: Int
maxUpdateTPS = 1000

render :: IORef RenderFPS -> World -> IO Picture
render fpsRef w = do
  now <- getMonotonicTime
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

  (mconcat <$>) $ sequence $
    (map (\c -> fmap cameraRelative $ (handlePicture (1 / currentCameraScale)) c) $ gameObjectsPicture)
    ++ (map (handlePicture  (1 / currentCameraScale)) $ interfacePicture)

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

handleEvent :: Event -> World -> IO World
handleEvent (EventKey (SpecialKey KeyF1) Down _ _) world = changeFPSandTPS 10 world
handleEvent (EventKey (SpecialKey KeyF2) Down _ _) world = changeFPSandTPS 20 world
handleEvent (EventKey (SpecialKey KeyF3) Down _ _) world = changeFPSandTPS 30 world
handleEvent (EventKey (SpecialKey KeyF4) Down _ _) world = changeFPSandTPS 45 world
handleEvent (EventKey (SpecialKey KeyF5) Down _ _) world = changeFPSandTPS 60 world
handleEvent (EventKey (SpecialKey KeyF6) Down _ _) world = changeFPSandTPS 90 world
handleEvent (EventKey (SpecialKey KeyF7) Down _ _) world = changeFPSandTPS 120 world
handleEvent (EventKey (SpecialKey KeyF8) Down _ _) world = changeFPSandTPS 144 world
handleEvent (EventKey (SpecialKey KeyF9) Down _ _) world = changeFPSandTPS 1000 world
handleEvent (EventKey (Char '`') Down _ _) world = return world { worldDebugSettings = (worldDebugSettings world) { debugShowFPS = not $ debugShowFPS $ worldDebugSettings world } }
handleEvent (EventKey (Char '=') Down _ _) world = return world { worldDebugSettings = (worldDebugSettings world) { debugShowMenu = not $ debugShowMenu $ worldDebugSettings world } }
handleEvent (EventKey (Char '-') Down _ _) world = return world { worldDebugSettings = (worldDebugSettings world) { debugShowPieChart = not $ debugShowPieChart $ worldDebugSettings world } }
handleEvent (EventKey (Char '0') Down _ _) world = return world { worldDebugSettings = (worldDebugSettings world) { debugShowColliders = not $ debugShowColliders $ worldDebugSettings world } }
handleEvent ev@(EventKey key Down _ _) w =
  let wis = worldInputState w 
  in return $ w { worldInputState = addKeyToInputState key wis }
handleEvent ev@(EventKey key Up _ _) w =
  let wis = worldInputState w 
  in do
    let newWis = case key of
          MouseButton WheelUp   -> removeKeyOnNextFrameFromInputState key wis
          MouseButton WheelDown -> removeKeyOnNextFrameFromInputState key wis
          _                     -> removeKeyFromInputState key wis
    return $ w { worldInputState = newWis }
handleEvent (EventMotion mouse) w =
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
  w' <- oldUpdateWorld dt' w
  now <- getMonotonicTime

  let !elapsed = now - (tpsLastTime $ worldPerformanceStats w)
      (frames', lastTime', display') =
        if elapsed >= fpsDisplayRefreshRate
          then (0, now, fromIntegral (tpsFrames $ worldPerformanceStats w) / elapsed)
          else (tpsFrames $ worldPerformanceStats w, tpsLastTime $ worldPerformanceStats w, tpsDisplay $ worldPerformanceStats w)

  return $ w'
    { timePassed = timePassed w + realToFrac dt'
    , worldPerformanceStats = (worldPerformanceStats w')
      { tpsFrames = frames' + 1
      , tpsLastTime = lastTime'
      , tpsDisplay = display'
      }
    }


oldUpdateWorld :: Float -> World -> IO World
oldUpdateWorld dt w = do
  (w1, s1) <- timeWorld "update input      " $ return $ handleInput dt w
  (w2, s2) <- timeWorld "update AI         " $ updateAISystem dt w1
  (w3, s3) <- timeWorld "update movement   " $ updateMovementSystem dt w2
  (w4, s4) <- timeWorld "update collisions " $ updateCollisionSystem dt w3
  (w5, s5) <- timeWorld "update lifetime   " $ updateLifetimeSystem dt w4
  (w', scriptEvents, s6) <- timeWorldWithSmth "update scripts    " $ updateScripts dt w5

  (newW', events', s7) <- timeWorldWithSmth "rest update       " $ do 
    let (newEntities, events) = unzipMap $ (
            Map.map
            (\ed ->
              let compsAndEvents = map (
                    \comp ->
                      if isManaged comp && (let name = entityName $ componentEntity comp in name /= "Player" && name /= "Wall")
                        then (comp, [])
                        else (componentUpdate comp) dt comp w'
                    ) $ entityComponents ed :: [(Component, [WorldEvent])]
              in (ed { entityComponents = map fst compsAndEvents }, mconcat $ map snd compsAndEvents) :: (EntityData, [WorldEvent]))
          ) (worldEntityComponents w')
        newW = w' { worldEntityComponents = newEntities }

    let events' = scriptEvents ++ (mconcat $ Map.elems events) :: [WorldEvent]
    
    return $ (foldr (\event w ->
          case event of 
            DestroyEntity entity -> w { worldEntityComponents = Map.delete entity $ worldEntityComponents w }
            _ -> w ) newW events', events')

  (newW'', s8) <- timeWorld "handle events     " $ handleWorldEvents (return newW') (filter (not . isDestroyEntity) events')

  return newW'' { worldPerformanceStats = (worldPerformanceStats newW'') { updateStats = UpdatePerformanceStats s1 s2 s3 s4 s5 s6 s7 s8 } }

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


playerRenderComponent :: Entity -> String -> Component
playerRenderComponent entity spriteName = Component
  { componentEntity = entity
  , componentData = RenderData "Player" 5 False
  , componentPicture = DynamicPicture (
    \w _ ->
      let Just (TransformData pos _) = findTransformDataByEntity w entity
      in case getSprite w spriteName of
          Just pic -> translateByVector pos $ scale (fromIntegral $ playerDirection $ player w) 1 $ pic
          Nothing  -> mempty
    )
  , componentUpdate = componentNothingUpdate
  }

main :: IO ()
main = do
  startTime <- getMonotonicTime
  fpsRef <- newIORef (RenderFPS 0 startTime 0)
  
  lockFps <- newIORef 144
  lockFps2 <- newIORef (1 / 144)

  spritePool <- loadSprites

  let cameraEntity = Entity 2 "Camera"
      playerEntity = Entity 3 "Player"
      initialWorld = initWorldWithComponents
        Player { playerPosition = Vector2 0 0, score = 0, playerEntityId = playerEntity, playerDirection = 1 }
        [ transformComponent cameraEntity (Vector2 0 0) (Vector2 0 0)
        , followingCameraComponent cameraEntity playerEntity
        , Component cameraEntity (CameraData (LayerFilter (\_ -> True)) mainCameraScale) NoPicture componentNothingUpdate
        , Component
          cameraEntity
          ( ScriptData
            NoData
            (ComponentScript (\dt comp ed world ->
              let cameraComponent = find (hasComponentData CameraData) (entityComponents ed)
                  processedInput = processInputState $ worldInputState world
              in case cameraComponent of
                Just (c@Component { componentData = cd@(CameraData _ scale) }) ->
                  let newScale = scale * if inputActionMouseScrollUp processedInput
                                          then 1.1
                                          else if inputActionMouseScrollDown processedInput
                                          then 1 / 1.1
                                          else 1
                  in (ed
                      { entityComponents =
                          replaceComponent c (c { componentData = cd { cameraScale = newScale } })
                            (entityComponents ed)
                      }, [])
                _ -> (ed, [])
            ))
          )
          NoPicture
          componentNothingUpdate

        , Component
          playerEntity
          (RenderData "UI" 100 True)
          (DynamicPictureIO (\w _ -> do
              displayText <- rightAlignedTextIO 0.2 ("Score: " ++ show (worldScore w))
              return $ translateByVector (screenTopRightCorner w `addVec` (Vector2 (-30) (-40))) $ color white $ displayText))
          componentNothingUpdate
        , playerTransformComponent playerEntity (Vector2 0 0) (Vector2 0 0)
        , Component playerEntity (HealthData 40 100) NoPicture componentNothingUpdate
        , playerRenderComponent playerEntity "vampire"
        , gridRenderComponent (Entity 4 "Grid")
        , autoPistolComponent (Entity 3 "Player") 0.5
        -- , tpsCounterRenderComponent (Entity 5 "FPS Counter") "1" 0 fpsDisplayRefreshRate 0
        , displayDebugRenderComponent (Entity (-1) "Debug Menu")
        , targetMovementComponent (Entity 8 "Wall") (Vector2 0 150) (Vector2 70 150)
        , targetRenderComponent (Entity 8 "Wall")
        , targetMovementComponent (Entity 6 "Wall") (Vector2 0 150) (Vector2 150 0)
        , targetRenderComponent (Entity 6 "Wall")
        , targetMovementComponent (Entity 7 "Wall") (Vector2 0 150) (Vector2 150 70)
        , targetRenderComponent (Entity 7 "Wall")
        , spawnVillagerButtonComponent playerEntity
        , bloodExplosionComponent playerEntity
        , cooldownUIComponent
          (Entity 100 "BloodExplosionUI")
          playerEntity
          "BloodExplosion"
          "Q"
          (Vector2 (-100) (-280))
        , healthBarUIComponent (Entity 101 "HealthBarUI") playerEntity
        , circleColliderComponent playerEntity (CircleCollider 12 zeroVector)
        ]
        (Entity 2 "Camera")
        resolution
        lockFps
        lockFps2
        fpsRef

  let initialWorld' = foldr (\_ w -> spawnVillager w (Vector2 0 0)) initialWorld [1..200]

  playIO
    (InWindow "Human Survivors" resolution (100, 100))
    (makeColor 0.25 0.25 0.25 1)
    (lockFpsRef initialWorld')
    (lockFpsRef2 initialWorld')
    initialWorld' { timePassed = startTime, worldSpritePool = spritePool }
    (render fpsRef)
    handleEvent
    updateWorld

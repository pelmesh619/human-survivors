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
        partition (\Component { componentData = (RenderData _ _ interface) } -> interface) $
        sortOn (\Component { componentData = (RenderData _ z _) } -> z) $
        filter (not . isNoPicture . componentPicture) $
        filter (\Component { componentData = (RenderData layer _ _) } -> (runLayerFilter filterFunc) layer) $
        (findComponentsByComponentData w RenderData)

      cameraRelative = scale currentCameraScale currentCameraScale . translateByVector (negVec cameraPosition)

  (mconcat <$>) $ sequence $
    (map (\c -> fmap cameraRelative $ handlePicture c) $ gameObjectsPicture)
    ++ (map handlePicture $ interfacePicture)

  where
    handlePicture :: Component -> IO Picture
    handlePicture Component { componentPicture = NoPicture } = return mempty
    handlePicture Component { componentPicture = (StaticPicture pic) } = return pic
    handlePicture Component { componentPicture = DynamicPicture func } = return $ func w
    handlePicture Component { componentPicture = DynamicPictureIO func } = func w
    isNoPicture :: ComponentRenderer -> Bool
    isNoPicture NoPicture = True
    isNoPicture _ = False


pistolComponent :: Entity -> Float -> Component
pistolComponent entity timer = Component
  { componentEntity = entity
  , componentData = CooldownData timer 0
  , componentPicture = NoPicture
  , componentUpdate = updatePistolTimeComponent
  }

updatePistolTimeComponent dt comp w =
  let (CooldownData duration cooldown) = componentData comp
      isShot = inputActionShoot $ processInputState $ worldInputState w
  in 
    (comp { componentData = CooldownData duration (if cooldown > 0 then cooldown - dt else if isShot then duration else 0) }
    , if cooldown <= 0 && isShot then 
      [ CustomActionIO
          (\w -> do
            angle <- randomRIO (0.0, 2 * pi :: Float)
            let bulletEntityName = Entity (fromIntegral $ worldEntityCounter w + 1) "Bullet"
                shootVector = getMousePositionInWorld w `subVec` (playerPosition $ player w)

            return $ addComponents w 
              [ transformComponent bulletEntityName (playerPosition $ player w) ((normalize shootVector) `mulVec` 600)
              , limitedTimeComponent bulletEntityName 10
              , circleRenderComponent bulletEntityName (\w -> greyN $ sin $ realToFrac $ timePassed w) 10
              ])
      ] else []
    )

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
handleEvent (EventKey (Char '`') Down _ _) world = return world { debugMenu = not $ debugMenu world }
handleEvent (EventKey key Down _ _) w =
  let wis = worldInputState w 
  in return $ w { worldInputState = wis { pressedKeys = if elem key (pressedKeys wis) then pressedKeys wis else key : (pressedKeys wis) } }
handleEvent (EventKey key Up _ _) w =
  let wis = worldInputState w 
  in return $ w { worldInputState = wis { pressedKeys = filter (\k -> k /= key) (pressedKeys wis) } }
handleEvent (EventMotion mouse) w =
  let wis = worldInputState w 
  in return $ w { worldInputState = wis { inputStateMouse = mouse } }
handleEvent (EventResize resolution) w = return $ w { screenResolution = resolution }
handleEvent _ w = return $ w

handleInput dt w = let inputAction = processInputState (worldInputState w)
  in w { player = movePlayer (inputActionMovement inputAction `mulVec` (playerSpeed * dt)) (player w) }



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
    , worldPerformanceStats = (worldPerformanceStats w)
      { tpsFrames = frames' + 1
      , tpsLastTime = lastTime'
      , tpsDisplay = display'
      }
    }


oldUpdateWorld :: Float -> World -> IO World
oldUpdateWorld dt w = do
  let w1 = handleInput dt w
  w2 <- updateAISystem dt w1
  w3 <- updateMovementSystem dt w2
  w4 <- updateCollisionSystem dt w3
  w5 <- updateLifetimeSystem dt w4
  (w', scriptEvents) <- updateScripts dt w5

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
  let newW' = foldr (\event w ->
        case event of 
          DestroyEntity entity -> w { worldEntityComponents = Map.delete entity $ worldEntityComponents w }
          _ -> w ) newW events'

  handleWorldEvents (return newW') (filter (not . isDestroyEntity) events') 
  where
    isTransform = hasComponentData TransformData
    isManaged comp = hasComponentData TransformData comp
                  || hasComponentData LifetimeData comp
                  || hasComponentData CircleColliderData comp
                  || hasComponentData AIData comp
                  || hasComponentData ScriptData comp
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

  let cameraEntity = Entity 2 "Camera"
      playerEntity = Entity 3 "Player"
      initialWorld = initWorldWithComponents
        Player { playerPosition = Vector2 0 0, score = 0, playerEntityId = playerEntity }
        [ transformComponent cameraEntity (Vector2 0 0) (Vector2 0 0)
        , followingCameraComponent cameraEntity playerEntity
        , Component cameraEntity (CameraData (LayerFilter (\_ -> True)) mainCameraScale) NoPicture componentNothingUpdate

        , Component
          playerEntity
          (RenderData "UI" 100 True)
          (DynamicPictureIO (\w -> do
              displayText <- rightAlignedTextIO 0.2 ("Score: " ++ show (worldScore w))
              return $ translateByVector (screenTopRightCorner w `addVec` (Vector2 (-30) (-40))) $ color white $ displayText))
          componentNothingUpdate
        , playerTransformComponent playerEntity (Vector2 0 0) (Vector2 0 0)
        , Component playerEntity (HealthData 40 100) NoPicture componentNothingUpdate
        , (circleRenderComponent playerEntity (\_ -> cyan) 20) { componentData = RenderData "Player" 5 False }
        , gridRenderComponent (Entity 4 "Grid")
        , pistolComponent (Entity 3 "Player") 0
        , tpsCounterRenderComponent (Entity 5 "FPS Counter") "1" 0 fpsDisplayRefreshRate 0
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
    initialWorld' { timePassed = startTime, debugMenu = True }
    (render fpsRef)
    handleEvent
    updateWorld

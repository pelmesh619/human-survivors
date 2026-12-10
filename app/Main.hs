{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Control.Concurrent (threadDelay)

import Data.Fixed (mod')
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List (partition, sortOn)

import GHC.Clock (getMonotonicTime)

import System.Random (randomIO, randomRIO)

import Graphics.Gloss
import Graphics.Gloss.Interface.IO.Game

import Input
import Types
import Player
import Render
import Constants
import Camera
import Transform
import World
import VectorMath
import StringUtils

cameraEntity :: Entity
cameraEntity = Entity 2 "Camera"

resolution :: (Int, Int)
resolution = (1280, 720)

renderComponent :: Entity -> Component
renderComponent entity = Component
  { componentEntity = entity
  , componentData = RenderData "Object" 0 False
  , componentPicture = NoPicture
  , componentUpdate = updateRenderComponent
  }

updateRenderComponent dt comp w = 
  let Just (TransformData (Vector2 x y) _) = findTransformDataByEntity w (componentEntity comp)
  in (comp { componentPicture = StaticPicture $ translate x y $ color (greyN $ sin $ realToFrac $ timePassed w) $ circleSolid 10 }, [])

playerTransformComponent :: Entity -> Position -> Velocity -> Component
playerTransformComponent entity pos vel = Component
  { componentEntity = entity
  , componentData = TransformData pos vel
  , componentPicture = NoPicture
  , componentUpdate = \dt comp w -> (playerTransformComponent entity (playerPosition $ player w) vel, [])
  }

gridRenderComponent :: Entity -> Component
gridRenderComponent entity = Component
  { componentEntity = entity
  , componentData = RenderData "Background" (-5) False
  , componentPicture = StaticPicture $ let transparentWhite = makeColor 0.5 0.5 0.5 1
      in mconcat $ map (color transparentWhite) (
        (map (\x -> line [(x, -500), (x, 500)]) [-500, -480 .. 500]) ++ 
        (map (\y -> line [(-500, y), (500, y)]) [-500, -480 .. 500])
      )
  , componentUpdate = \_ comp _ -> (comp, [])
  }

playerRenderComponent :: Entity -> Position -> Component
playerRenderComponent entity (Vector2 x y) = Component
  { componentEntity = entity
  , componentData = RenderData "Player" 5 False
  , componentPicture = StaticPicture $ translate x y $ color cyan $ circleSolid 20
  , componentUpdate = (\_ comp w -> let Just (TransformData pos _) = findTransformDataByEntity w entity in (playerRenderComponent entity pos, []))
  
  }

tpsCounterRenderComponent :: Entity -> String -> Float -> Double -> Double -> Component
tpsCounterRenderComponent entity fps dt rate setTime = Component
  { componentEntity = entity
  , componentData = RenderData "Interface" 5 True
  , componentPicture = StaticPicture $ translate (-200) (200) $ scale 0.2 0.2 $ color white $ ((text ("Real TPS: " ++ fps)) <> (translate 0 (-100) $ text ("dt: " ++ show dt)))
  , componentUpdate = \newDt comp w ->
    let time = timePassed w - timePassed w `mod'` rate 
        (effFps, effDt) = if time /= setTime then (roundToStr 2 (1.0 / (if newDt == 0 then 1.0 else newDt)), newDt) else (fps, dt)
    in ( tpsCounterRenderComponent (componentEntity comp) effFps effDt rate time
      , []
      )
  }

displayDebugRenderComponent :: Entity -> Component
displayDebugRenderComponent entity = Component
  { componentEntity = entity
  , componentData = RenderData "Debug Menu" 9999 True
  , componentPicture = NoPicture
  , componentUpdate =
    (\_ comp w -> 
      let picture = if not $ debugMenu w then NoPicture else DynamicPicture (\fpsRef _ -> do
            fpsData <- readIORef fpsRef
            let fps = rCurrent fpsData
                topLeftCorner = screenTopLeftCorner w `addVec` (Vector2 30 (-40))
                (screenX, screenY) = screenResolution w
                lines = 
                  [ "FPS: " ++ fps
                  , "Components: " ++ (show $ length (worldComponents w))
                  , "Screen: " ++ show screenX ++ "x" ++ show screenY
                  , "TPS: " ++ (fpsDisplay w)
                  ]
                entityLines = map (
                  \(i, ent) -> "  " ++ show i ++ ". Entity #" ++ show (entityId ent) ++ " " ++ entityName ent 
                    ++ ", " ++ show (countComponentsByEntity w ent) ++ "c"
                  ) (zip [0..] (worldEntities w))
                
                picture = mconcat $ map (
                    \(i, line) ->
                      translateByVector (topLeftCorner `addVec` ((Vector2 0 (-40)) `mulVec` i)) $ 
                      scale 0.2 0.2 $ color green $ text line
                  ) (zip [0..] lines)
                  ++ map (
                    \(i, line) ->
                      translateByVector (topLeftCorner `addVec` (Vector2 0 (-160)) `addVec` ((Vector2 0 (-20)) `mulVec` i)) $ 
                      scale 0.1 0.1 $ color green $ text line
                  ) (zip [0..] entityLines)
            
            return picture
            )
      in (comp { componentPicture = picture }, [])
    )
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

render :: IORef RenderFPS -> World -> IO Picture
render fpsRef w = do
  now <- getMonotonicTime
  fpsData <- readIORef fpsRef
  let elapsed = now - rLastTime fpsData
      newFrames = rFrames fpsData + 1
  
  currentFps <- if elapsed >= fpsDisplayRefreshRate
    then do
      let realFps = roundToStr 2 (fromIntegral newFrames / elapsed)
      writeIORef fpsRef (RenderFPS 0 now realFps)
      return realFps
    else do
      writeIORef fpsRef (fpsData { rFrames = newFrames })
      return (rCurrent fpsData)

  let cameraPosition = getCameraPosition w
      worldScorePic = translate (-280) 250 $ scale 0.2 0.2 $ color white $ text ("worldScore: " ++ show (worldScore w))

  let (interfacePicture, gameObjectsPicture) = 
        partition (\Component { componentData = (RenderData _ _ interface) } -> interface) $ 
        sortOn (\Component { componentData = (RenderData _ z _) } -> z) $
        filter (not . isNoPicture . componentPicture)
        (findComponentsByComponentData w RenderData)

      cameraRelative = scale mainCameraScale mainCameraScale . translateByVector (negVec cameraPosition)

  (mconcat <$>) $ sequence $
    (map (\c -> fmap cameraRelative $ handlePicture c) $ gameObjectsPicture)
    ++ (map handlePicture $ interfacePicture)
    ++ [return worldScorePic]

  where
    handlePicture :: Component -> IO Picture
    handlePicture Component { componentPicture = NoPicture } = return mempty
    handlePicture Component { componentPicture = (StaticPicture pic) } = return pic
    handlePicture Component { componentPicture = DynamicPicture func } = func fpsRef w
    isNoPicture :: ComponentRenderer -> Bool
    isNoPicture NoPicture = True
    isNoPicture _ = False

limitedTimeComponent :: Entity -> Float -> Component
limitedTimeComponent entity timer = Component
      { componentEntity = entity
      , componentData = HealthData timer
      , componentPicture = NoPicture
      , componentUpdate = updateLimitedTimeComponent
      }

updateLimitedTimeComponent dt comp w =
  let HealthData timer = componentData comp
  in ( limitedTimeComponent (componentEntity comp) (timer - dt), if timer > 0 then [] else [DestroyEntity (componentEntity comp)] )

pistolComponent :: Entity -> Float -> Component
pistolComponent entity timer = Component
      { componentEntity = entity
      , componentData = HealthData timer
      , componentPicture = NoPicture
      , componentUpdate = updatePistolTimeComponent
      }

updatePistolTimeComponent dt comp w =
  let HealthData timer = componentData comp
      isShot = inputActionShoot $ processInputState $ worldInputState w
  in 
    (comp { componentData = HealthData (if timer > 0 then timer - dt else if isShot then 1 else 0) }
    , if timer <= 0 && isShot then 
      [ CustomActionIO
          (\w -> do
            angle <- randomRIO (0.0, 2 * pi :: Float)
            let bulletEntityName = Entity (fromIntegral $ worldEntityCounter w + 1) "Bullet"
                shootVector = (uncurry Vector2) (inputActionMouse $ processInputState $ worldInputState w)
                      `addVec` getCameraPosition w `subVec` (playerPosition $ player w)

            return $ addComponents w 
              [ transformComponent bulletEntityName (playerPosition $ player w) ((normalize shootVector) `mulVec` 600)
              , limitedTimeComponent bulletEntityName 3
              , renderComponent bulletEntityName
              ])
      ] else []
    )

changeFPS :: Int -> World -> IO World
changeFPS fps world = do
  writeIORef (lockFpsRef world) fps
  writeIORef (lockFpsRef2 world) (1 / fromIntegral fps)
  return world { targetDt = 1 / fromIntegral fps }

handleEvent :: Event -> World -> IO World
handleEvent (EventKey (SpecialKey KeyF1) Down _ _) world = changeFPS 10 world
handleEvent (EventKey (SpecialKey KeyF2) Down _ _) world = changeFPS 20 world
handleEvent (EventKey (SpecialKey KeyF3) Down _ _) world = changeFPS 30 world
handleEvent (EventKey (SpecialKey KeyF4) Down _ _) world = changeFPS 45 world
handleEvent (EventKey (SpecialKey KeyF5) Down _ _) world = changeFPS 60 world
handleEvent (EventKey (SpecialKey KeyF6) Down _ _) world = changeFPS 90 world
handleEvent (EventKey (SpecialKey KeyF7) Down _ _) world = changeFPS 120 world
handleEvent (EventKey (SpecialKey KeyF8) Down _ _) world = changeFPS 144 world
handleEvent (EventKey (SpecialKey KeyF9) Down _ _) world = changeFPS 1000 world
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
updateWorld _ w = do
  now <- getMonotonicTime
  let !rawDt = now - lastUpdate w
      !clampedDt = min rawDt 0.25 
      !newAcc = accumulator w + clampedDt
      !fixedDt = targetDt w

  let !minFrameTime = if targetFps w > 0 then 1.0 / targetFps w else 0
  if minFrameTime > 0 && rawDt < minFrameTime
    then do
      smartSleep (minFrameTime - rawDt)
      return w
    else do
      let !elapsed = now - fpsLastTime w
          (frames', lastTime', display') =
            if elapsed >= fpsDisplayRefreshRate
              then (0, now, roundToStr 2 (fromIntegral (fpsFrames w) / elapsed))
              else (fpsFrames w, fpsLastTime w, fpsDisplay w)

      (wAfterTicks, remainingAcc, ticksExecuted) <- runFixedUpdates w newAcc fixedDt 0

      return $ wAfterTicks
        { lastUpdate  = now
        , accumulator = remainingAcc
        , fpsFrames   = frames' + ticksExecuted
        , fpsLastTime = lastTime'
        , fpsDisplay  = display'
        }


oldUpdateWorld :: Float -> World -> IO World
oldUpdateWorld dt w = do
  let newW = handleInput dt w
      (newComponents, events) = unzip $ (
          map (\comp -> (componentUpdate comp) dt comp newW)
        ) (worldComponents newW)
      newW' = newW { worldComponents = newComponents }

  handleWorldEvents (return newW') (mconcat events)


-- Run updates of the world for fixed dt
-- Returns updated world, reminder of given time and updates count
runFixedUpdates :: World -> Double -> Double -> Int -> IO (World, Double, Int)
runFixedUpdates w acc fixedDt count
  | acc < fixedDt = return (w, acc, count)
  | otherwise = do
    let !dt = realToFrac fixedDt
    newWorld <- oldUpdateWorld dt w
    runFixedUpdates
      newWorld { timePassed = timePassed w + fixedDt }
      (acc - fixedDt)
      fixedDt
      (count + 1)


smartSleep :: Double -> IO ()
smartSleep secondsToWait
  | secondsToWait <= 0 = return ()
  | secondsToWait > 0.002 = do
      let microseconds = floor ((secondsToWait - 0.0015) * 1e6)
      threadDelay microseconds
  | otherwise = return ()

handleWorldEvents :: IO World -> [WorldEvent] -> IO World
handleWorldEvents w [] = w
handleWorldEvents w (event:events) = handleWorldEvents (w >>= (handleWorldEvent event)) events

main :: IO ()
main = do
  startTime <- getMonotonicTime
  fpsRef <- newIORef (RenderFPS 0 startTime "0")
  
  lockFps <- newIORef 144
  lockFps2 <- newIORef (1 / 144)
  
  let initialWorld = initWorld
        Player { playerPosition = Vector2 0 0, score = 0 }
        [transformComponent cameraEntity (Vector2 0 0) (Vector2 0 0)
        , followingCameraComponent cameraEntity (Entity 3 "Player")
        , playerTransformComponent (Entity 3 "Player") (Vector2 0 0) (Vector2 0 0)
        , playerRenderComponent (Entity 3 "Player") zeroVector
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
        ]
        (Entity 2 "Camera")
        resolution
        (1 / 144)
        lockFps
        lockFps2

  playIO
    (InWindow "Haskell 2D Starter" resolution (100, 100))
    (makeColor 0.25 0.25 0.25 1)
    (lockFpsRef initialWorld)
    (lockFpsRef2 initialWorld)
    initialWorld { timePassed = startTime }
    (render fpsRef)
    handleEvent
    updateWorld
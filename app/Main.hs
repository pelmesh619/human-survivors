{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Data.Fixed (mod')
import Data.IORef (IORef, newIORef, readIORef, writeIORef)

import Text.Printf

import GHC.Clock (getMonotonicTime)

import System.Random (randomIO, randomRIO)

import Graphics.Gloss
import Graphics.Gloss.Interface.IO.Game

import Input
import Types
import Player
import Constants
import Camera
import Transform
import World
import VectorMath

cameraEntity :: Entity
cameraEntity = Entity 2 "Camera"

resolution :: (Int, Int)
resolution = (1280, 720)

renderComponent :: Entity -> Component
renderComponent entity = Component
  { componentEntity = entity
  , componentData = HealthData 0
  , componentPicture = mempty
  , componentUpdate = updateRenderComponent
  }

updateRenderComponent dt comp w = 
  let HealthData counter = componentData comp
      Just transform = findTransformByEntity w (componentEntity comp)
    in helper (componentData transform) counter
  where
    helper (TransformData (Vector2 x y) _) counter = (Component
      { componentEntity = componentEntity comp
      , componentData = HealthData (counter + dt)
      , componentPicture = translate x y $ color (greyN (sin counter)) $ circleSolid 10
      , componentUpdate = updateRenderComponent
      }, [])
    helper _ _ = (comp, [])

playerTransformComponent :: Entity -> Position -> Velocity -> Component
playerTransformComponent entity pos vel = Component
  { componentEntity = entity
  , componentData = TransformData pos vel
  , componentPicture = mempty
  , componentUpdate = \dt comp w -> (playerTransformComponent entity (playerPosition $ player w) vel, [])
  }

gridRenderComponent :: Entity -> Component
gridRenderComponent entity = Component
  { componentEntity = entity
  , componentData = HealthData 0
  , componentPicture = let transparentWhite = makeColor 0.2 0.2 0.2 1
      in mconcat $ map (color transparentWhite) (
        (map (\x -> line [(x, -500), (x, 500)]) [-500, -480 .. 500]) ++ 
        (map (\y -> line [(-500, y), (500, y)]) [-500, -480 .. 500])
      )
  , componentUpdate = \_ comp _ -> (comp, [])
  }

initialWorld :: World
initialWorld = World
  { player = Player { playerPosition = Vector2 0 0, score = 0 }
  , worldEntities = [cameraEntity, Entity 3 "Player"]
  , worldComponents = 
    [ -- renderComponent (Entity 1 "Circle")
    -- , transformComponent (Entity 1 "Circle") (Vector2 0 0) (Vector2 0 0)
    transformComponent cameraEntity (Vector2 0 0) (Vector2 0 0)
    , followingCameraComponent cameraEntity (Entity 3 "Player")
    , playerTransformComponent (Entity 3 "Player") (Vector2 0 0) (Vector2 0 0)
    , gridRenderComponent (Entity 4 "Grid")
    , pistolComponent (Entity 3 "Player") 0
    ]
    -- ++ (mconcat $ map (\x -> [renderComponent (Entity x "Circle"), transformComponent (Entity x "Circle") (Vector2 (((fromIntegral x) `mod'` 10.0) * 50) ((fromIntegral (x `div` 10) * 50))) (Vector2 0 0)]) [6..400])
    -- ++ [fpsCounterRenderComponent (Entity 5 "FPS Counter") 1 0]
  , targetX   = 0
  , targetDir = 150
  , worldScore     = 0
  , worldInputState = InputState [] (0, 0)
  , activeCamera = Entity 2 "Camera"
  , timePassed = 0
  , screenResolution = resolution
  }

data RenderFPS = RenderFPS
  { rFrames   :: !Int
  , rLastTime :: !Double
  , rCurrent  :: !String
  }

fpsCounterRenderComponent :: Entity -> Integer -> Float -> Component
fpsCounterRenderComponent entity fps dt = Component
      { componentEntity = entity
      , componentData = NoData
      , componentPicture = translate (-100) 0 $ scale 0.2 0.2 $ color white $ ((text ("FPS: " ++ show fps)) <> (translate 0 (-100) $ text ("dt: " ++ show dt)))
      , componentUpdate = updateFPSCounterRenderComponent
      }

updateFPSCounterRenderComponent dt comp w =
  ( fpsCounterRenderComponent (componentEntity comp) (round (1.0 / (if dt == 0 then 1.0 else dt))) dt
  , []
  )

roundToStr :: (PrintfArg a, Floating a) => Int -> a -> String
roundToStr = printf "%0.*f"

render :: IORef RenderFPS -> World -> IO Picture
render fpsRef w = do
  now <- getMonotonicTime
  fpsData <- readIORef fpsRef
  let elapsed = now - rLastTime fpsData
      newFrames = rFrames fpsData + 1
  
  currentFps <- if elapsed >= 1.0
    then do
      let realFps = roundToStr 2 (fromIntegral newFrames / elapsed)
      writeIORef fpsRef (RenderFPS 0 now realFps)
      return realFps
    else do
      writeIORef fpsRef (fpsData { rFrames = newFrames })
      return (rCurrent fpsData)

  let Just camera = findTransformByEntity w (activeCamera w)
      TransformData (Vector2 cx cy) _ = componentData camera
      Vector2 px py = playerPosition $ player w
      playerPic = translate px py $ color cyan $ circleSolid 20
      targetPic = translate (targetX w) 150 $ color rose $ rectangleSolid 60 20
      worldScorePic = translate (-280) 250 $ scale 0.2 0.2 $ color white $ text ("worldScore: " ++ show (worldScore w))
      (screenX, screenY) = screenResolution w
      topLeftCornerX = fromIntegral (-(screenX `div` 2) + 30)
      topLeftCornerY = fromIntegral ((screenY `div` 2) - 40)

      realFpsPic = translate topLeftCornerX topLeftCornerY $ scale 0.2 0.2 $ color green $ text ("FPS: " ++ currentFps)
      objectCounter = translate topLeftCornerX (topLeftCornerY - 40) $ scale 0.2 0.2 $ color green $ text ("Components: " ++ (show $ length (worldComponents w)))
      screenText = translate topLeftCornerX (topLeftCornerY - 80) $ scale 0.2 0.2 $ color green $ text ("Screen: " ++ show screenX ++ "x" ++ show screenY)

  -- putStrLn $ show $ processInputState (worldInputState w)

  let (interfacePicture, gameObjectsPicture) = 
        partition (\Component { componentData = (RenderData _ _ interface) } -> interface) $ 
        sortOn (\Component { componentData = (RenderData _ z _) } -> z)
        (findComponentsByComponentData w RenderData)

  return $ (mconcat $ 
      map (scale mainCameraScale mainCameraScale . translate (-cx) (-cy)) 
      ([targetPic] ++ (map componentPicture $ gameObjectsPicture))
      )
    <> (mconcat $ map componentPicture $ interfacePicture)
    <> worldScorePic
    <> realFpsPic
    <> objectCounter
    <> screenText

limitedTimeComponent :: Entity -> Float -> Component
limitedTimeComponent entity timer = Component
      { componentEntity = entity
      , componentData = HealthData timer
      , componentPicture = mempty
      , componentUpdate = updateLimitedTimeComponent
      }

updateLimitedTimeComponent dt comp w =
  let HealthData timer = componentData comp
  in ( limitedTimeComponent (componentEntity comp) (timer - dt), if timer > 0 then [] else [DestroyEntity (componentEntity comp)] )

pistolComponent :: Entity -> Float -> Component
pistolComponent entity timer = Component
      { componentEntity = entity
      , componentData = HealthData timer
      , componentPicture = mempty
      , componentUpdate = updatePistolTimeComponent
      }

updatePistolTimeComponent dt comp w =
  let HealthData timer = componentData comp
      isShot = inputActionShoot $ processInputState $ worldInputState w
  in 
    (pistolComponent (componentEntity comp) (if timer > 0 then timer - dt else if isShot then 1 else 0)
    , if timer <= 0 && isShot then 
      [ CustomActionIO
          (\w -> do
            angle <- randomRIO (0.0, 2 * pi :: Float)
            let bulletEntityName = Entity (worldScore w + 100) "Bullet"
                shootVector = (uncurry Vector2) (inputActionMouse $ processInputState $ worldInputState w)
                      `addVec` getCameraPosition w `subVec` (playerPosition $ player w)

            return $ addComponents w 
              [ transformComponent bulletEntityName (playerPosition $ player w) ((normalize shootVector) `mulVec` 600)
              , limitedTimeComponent bulletEntityName 3
              , renderComponent bulletEntityName
              ])
      ] else []
    )


handleEvent :: Event -> World -> IO World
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


printList :: Show a => [a] -> IO ()
printList (a:[]) = putStrLn $ show a
printList (a:as) = do
  putStrLn $ show a
  printList as

updateWorld :: Float -> World -> IO World
updateWorld _ w = do
  now <- getMonotonicTime
  let !rawDt = now - timePassed w
      !dt = realToFrac $ min rawDt 0.0167
      nextX = targetX w + targetDir w * dt
      newW = handleInput dt w
      (clampedX, nextDir)
        | nextX > 250  = (250, -abs (targetDir newW))
        | nextX < -250 = (-250, abs (targetDir newW))
        | otherwise    = (nextX, targetDir newW)
      p = player newW
      (Vector2 px py) = playerPosition p 
      hit = abs (px - clampedX) < 40 && abs (py - 150) < 20
      newWorldScore = if hit then worldScore w + 1 else worldScore newW
      newPlayerPosition = if hit then (Vector2 0 (-150)) else (Vector2 px py)

  let (newComponents, events) = unzip $ (
          map (\comp -> (componentUpdate comp) dt comp newW)
        ) (worldComponents newW)
      newW' = newW { targetX = clampedX
        , targetDir = nextDir
        , worldScore = newWorldScore
        , player = p { playerPosition = newPlayerPosition }
        , worldComponents = newComponents
        , timePassed = now
        }
  handleWorldEvents (return $ newW') (mconcat events)

handleWorldEvents :: IO World -> [WorldEvent] -> IO World
handleWorldEvents w [] = w
handleWorldEvents w (event:events) = handleWorldEvents (w >>= (handleWorldEvent event)) events

main :: IO ()
main = do
  startTime <- getMonotonicTime
  fpsRef <- newIORef (RenderFPS 0 startTime "0")
  
  playIO
    (InWindow "Haskell 2D Starter" resolution (100, 100))
    (makeColor 0.0 0.05 0.2 1)
    1000
    initialWorld { timePassed = startTime }
    (render fpsRef)
    handleEvent
    updateWorld
{-# LANGUAGE BangPatterns #-}
module Main (main) where

import Data.Fixed (mod')
import Data.IORef (IORef, newIORef, readIORef, writeIORef)

import Text.Printf

import GHC.Clock (getMonotonicTime)

import System.Random (randomIO, randomRIO)

import Graphics.Gloss
import Graphics.Gloss.Interface.IO.Game

import Types
import Player
import Constants
import Camera
import Transform
import World
import VectorMath

cameraEntity :: Entity
cameraEntity = Entity 2 "Camera"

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
      , componentPicture = translate x y $ color (greyN (sin counter)) $ circleSolid 20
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
    ]
    -- ++ (mconcat $ map (\x -> [renderComponent (Entity x "Circle"), transformComponent (Entity x "Circle") (Vector2 (((fromIntegral x) `mod'` 10.0) * 50) ((fromIntegral (x `div` 10) * 50))) (Vector2 0 0)]) [6..400])
    -- ++ [fpsCounterRenderComponent (Entity 5 "FPS Counter") 1 0]
  , targetX   = 0
  , targetDir = 150
  , worldScore     = 0
  , worldInputState = InputState False False False False
  , activeCamera = Entity 2 "Camera"
  , timePassed = 0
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
      realFpsPic = translate (-280) 210 $ scale 0.2 0.2 $ color green $ text ("FPS: " ++ currentFps)
      objectCounter = translate (-280) 170 $ scale 0.2 0.2 $ color green $ text ("Components: " ++ (show $ length (worldComponents w)))

  return $ (mconcat $ 
      map (scale mainCameraScale mainCameraScale . translate (-cx) (-cy)) 
      ([playerPic, targetPic] ++ map componentPicture (worldComponents w))
      )
    <> worldScorePic
    <> realFpsPic
    <> objectCounter

limitedTimeComponent :: Entity -> Float -> Component
limitedTimeComponent entity timer = Component
      { componentEntity = entity
      , componentData = HealthData timer
      , componentPicture = mempty
      , componentUpdate = updateLimitedTimeComponent
      }

updateLimitedTimeComponent dt comp w =
  let Just (HealthData timer) = findComponentDataByEntity w (componentEntity comp) HealthData
  in ( limitedTimeComponent (componentEntity comp) (timer - dt), if timer > 0 then [] else [DestroyEntity (componentEntity comp)] )


handleEvent :: Event -> World -> IO World
handleEvent (EventKey (SpecialKey KeyLeft)  Down _ _) w = return $ w { worldInputState = (worldInputState w) { pressedLeft = True } }
handleEvent (EventKey (SpecialKey KeyRight) Down _ _) w = return $ w { worldInputState = (worldInputState w) { pressedRight = True } }
handleEvent (EventKey (SpecialKey KeyUp)    Down _ _) w = return $ w { worldInputState = (worldInputState w) { pressedUp = True } }
handleEvent (EventKey (SpecialKey KeyDown)  Down _ _) w = return $ w { worldInputState = (worldInputState w) { pressedDown = True } }
handleEvent (EventKey (SpecialKey KeyLeft)  Up _ _) w = return $ w { worldInputState = (worldInputState w) { pressedLeft = False } }
handleEvent (EventKey (SpecialKey KeyRight) Up _ _) w = return $ w { worldInputState = (worldInputState w) { pressedRight = False } }
handleEvent (EventKey (SpecialKey KeyUp)    Up _ _) w = return $ w { worldInputState = (worldInputState w) { pressedUp = False } }
handleEvent (EventKey (SpecialKey KeyDown)  Up _ _) w = return $ w { worldInputState = (worldInputState w) { pressedDown = False } }
handleEvent _ w = return $ w

handleInput dt w = w { player = move (player w) }
  where
    input = worldInputState w
    applyIf cond f = if cond input then f else id

    move = applyIf pressedLeft  (movePlayer (Vector2 (-playerSpeed * dt) 0))
         . applyIf pressedRight (movePlayer (Vector2 (playerSpeed * dt) 0))
         . applyIf pressedUp    (movePlayer (Vector2 0 (playerSpeed * dt)))
         . applyIf pressedDown  (movePlayer (Vector2 0 (-playerSpeed * dt)))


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
      bulletEntityName = Entity (newWorldScore + 100) "Bullet"

  angle <- randomRIO (0.0, 2 * pi :: Float)

  let newWw = if not hit then newW
        else newW { worldComponents = worldComponents newW ++ 
          [transformComponent bulletEntityName (Vector2 0 0) (vecFromAngle angle `mulVec` 400), limitedTimeComponent bulletEntityName 5, renderComponent bulletEntityName] 
        }
      (newComponents, events) = unzip $ (
          map (\comp -> (componentUpdate comp) dt comp newWw)
        ) (worldComponents newWw)
      newW' = newWw { targetX = clampedX
        , targetDir = nextDir
        , worldScore = newWorldScore
        , player = p { playerPosition = newPlayerPosition }
        , worldComponents = newComponents
        , timePassed = now
        }
  return $ foldr (\x acc -> handleWorldEvent x acc) newW' (mconcat events)

main :: IO ()
main = do
  startTime <- getMonotonicTime
  fpsRef <- newIORef (RenderFPS 0 startTime "0")
  
  playIO
    (InWindow "Haskell 2D Starter" (640, 600) (100, 100))
    (makeColor 0.0 0.05 0.2 1)
    10000
    initialWorld { timePassed = startTime }
    (render fpsRef)
    handleEvent
    updateWorld
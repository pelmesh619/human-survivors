module Main (main) where

import Graphics.Gloss
import Graphics.Gloss.Interface.Pure.Game

import Types
import Player
import Constants

-- 1. Pure Game State
data World = World
  { player :: Player
  , worldEntities :: [Entity]
  , worldComponents :: [Component]
  , targetX   :: Float
  , targetDir :: Float
  , worldScore     :: Int
  , worldInputState :: InputState
  }

initialWorld :: World
initialWorld = World
  { player = Player { playerPosition = Vector2 0 0, score = 0 }
  , targetX   = 0
  , targetDir = 150
  , worldScore     = 0
  , worldInputState = InputState False False False False
  }

-- 2. Render: Picture is a Monoid! Combine layers with <> or mconcat
render :: World -> Picture
render w =
  let Vector2 px py = playerPosition $ player w
      playerPic = translate px py $ color cyan $ circleSolid 20
      transparentWhite = makeColor 0.2 0.2 0.2 1
      targetPic = translate (targetX w) 150 $ color rose $ rectangleSolid 60 20
      worldScorePic  = translate (-280) 250 $ scale 0.2 0.2 $ color white $ text ("worldScore: " ++ show (worldScore w))
  in mconcat (map (\x -> translate 0 0 $ color transparentWhite $ line [(x, -500), (x, 500)]) [-500, -480 .. 500])
    <> mconcat (map (\y -> translate 0 0 $ color transparentWhite $ line [(-500, y), (500, y)]) [-500, -480 .. 500])
    <> mconcat [playerPic, targetPic, worldScorePic]

-- 3. Input Handling: Event -> World -> World
handleEvent :: Event -> World -> World
handleEvent (EventKey (SpecialKey KeyLeft)  Down _ _) w = w { worldInputState = (worldInputState w) { pressedLeft = True } }
handleEvent (EventKey (SpecialKey KeyRight) Down _ _) w = w { worldInputState = (worldInputState w) { pressedRight = True } }
handleEvent (EventKey (SpecialKey KeyUp)    Down _ _) w = w { worldInputState = (worldInputState w) { pressedUp = True } }
handleEvent (EventKey (SpecialKey KeyDown)  Down _ _) w = w { worldInputState = (worldInputState w) { pressedDown = True } }
handleEvent (EventKey (SpecialKey KeyLeft)  Up _ _) w = w { worldInputState = (worldInputState w) { pressedLeft = False } }
handleEvent (EventKey (SpecialKey KeyRight) Up _ _) w = w { worldInputState = (worldInputState w) { pressedRight = False } }
handleEvent (EventKey (SpecialKey KeyUp)    Up _ _) w = w { worldInputState = (worldInputState w) { pressedUp = False } }
handleEvent (EventKey (SpecialKey KeyDown)  Up _ _) w = w { worldInputState = (worldInputState w) { pressedDown = False } }
handleEvent _ w = w

handleInput :: World -> World
handleInput w = 
  let w1 = if pressedLeft $ worldInputState w then w { player = movePlayer (Vector2 (-playerSpeed) 0) (player w) } else w in
    let w2 = if pressedRight $ worldInputState w1 then w1 { player = movePlayer (Vector2 playerSpeed 0) (player w1) } else w1 in
      let w3 = if pressedUp $ worldInputState w2 then w2 { player = movePlayer (Vector2 0 playerSpeed) (player w2) } else w2 in
        if pressedDown $ worldInputState w3 then w3 { player = movePlayer (Vector2 0 (-playerSpeed)) (player w3) } else w3

-- 4. Time Step: DeltaTime -> World -> World
updateWorld :: Float -> World -> World
updateWorld dt w =
  let nextX = targetX w + targetDir w * dt
      newW = handleInput w
      (clampedX, nextDir)
        | nextX > 250  = (250, -abs (targetDir newW))
        | nextX < -250 = (-250, abs (targetDir newW))
        | otherwise    = (nextX, targetDir newW)
      p = player newW
      (Vector2 px py) = playerPosition p 
      hit = abs (px - clampedX) < 40 && abs (py - 150) < 20
      newWorldScore = if hit then worldScore w + 1 else worldScore newW
      newPlayerPosition = if hit then (Vector2 0 (-150)) else (Vector2 px py)
  in newW { targetX = clampedX, targetDir = nextDir, worldScore = newWorldScore, player = p { playerPosition = newPlayerPosition } }

-- 5. Entry Point
main :: IO ()
main = play
  (InWindow "Haskell 2D Starter" (640, 600) (100, 100))
  black        -- Background color
  60           -- FPS
  initialWorld
  render
  handleEvent
  updateWorld

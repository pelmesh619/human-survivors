module Player where

import Types

movePlayer :: (Float, Float) -> Player -> Player
movePlayer (dx, dy) player =
  let (Position (x, y)) = playerPosition player
  in player { playerPosition = Position (x + dx, y + dy) }

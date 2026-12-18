module Player where

import Types
import VectorMath

movePlayer :: Vector2 Float -> Player -> Player
movePlayer dv@(Vector2 x _) player = player 
  { playerPosition = playerPosition player `addVec` dv
  , playerDirection = if x > 0 then 1 else if x < 0 then -1 else playerDirection player
  }

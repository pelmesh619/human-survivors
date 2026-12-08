module Player where

import Types
import VectorMath

movePlayer :: Vector2 Float -> Player -> Player
movePlayer dv player = player { playerPosition = playerPosition player `addVec` dv }

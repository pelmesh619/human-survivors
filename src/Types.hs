module Types where

import Graphics.Gloss

data Vector2 a = Vector2 a a
  deriving (Show)

addVec :: Num a => Vector2 a -> Vector2 a -> Vector2 a
addVec (Vector2 x y) (Vector2 a b) = Vector2 (x + a) (y + b)

mulVec :: Num a => Vector2 a -> a -> Vector2 a
mulVec (Vector2 x y) k = Vector2 (x * k) (y * k)

type Position = Vector2 Float
type Velocity = Vector2 Float

data Player = Player
  { playerPosition :: Position
  , score     :: Int
  }

data InputState = InputState
  { pressedUp :: Bool
  , pressedLeft :: Bool
  , pressedDown :: Bool
  , pressedRight :: Bool
  }
  
data Entity = Entity
  { entityId :: Int
  , entityName :: Int
  }

data ComponentData
  = TransformData Position Velocity
  | HealthData Int
  | NoData
  deriving (Show)

data Component = Component
  { componentEntity :: Entity
  , componentData :: ComponentData
  , componentPicture :: Picture
  , componentUpdate :: Float -> Component -> Component
  }

transformComponent :: Entity -> Position -> Velocity -> Component
transformComponent entity pos vel = Component
  { componentEntity = entity
  , componentData = TransformData pos vel
  , componentPicture = mempty
  , componentUpdate = updateTransformComponent
  }

updateTransformComponent dt comp =
  let TransformData pos vel = componentData comp
      newPosition = vel `mulVec` dt `addVec` pos
    in transformComponent (componentEntity comp) newPosition vel

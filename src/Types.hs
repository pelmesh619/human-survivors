module Types where

import Data.Data

import Graphics.Gloss

data Vector2 a = Vector2 a a
  deriving (Show)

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
  , entityName :: String
  }
  deriving (Eq, Show, Ord)

data ComponentData
  = TransformData Position Velocity
  | HealthData Float
  | EntityData Entity
  | RenderData
  { renderLayer :: String
  , renderZ :: Int
  , renderAsInterface :: Bool
  }
  | NoData
  deriving (Show, Data, Typeable)

data Component = Component
  { componentEntity :: Entity
  , componentData :: ComponentData
  , componentPicture :: Picture
  , componentUpdate :: Float -> Component -> World -> (Component, [WorldEvent])
  }

data World = World
  { player :: Player
  , worldEntities :: [Entity]
  , worldComponents :: [Component]
  , targetX   :: Float
  , targetDir :: Float
  , worldScore     :: Int
  , worldInputState :: InputState
  , activeCamera :: Entity
  , timePassed :: !Double
  }

data WorldEvent 
  = CustomAction (World -> World)
  | DestroyEntity Entity

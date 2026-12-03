module Types where

data Position = Position (Float, Float)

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


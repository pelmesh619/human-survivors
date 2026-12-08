module Input where

import Graphics.Gloss.Interface.IO.Interact

import Types
import VectorMath

data InputAction = InputAction
  { inputActionMovement :: Vector2 Float
  , inputActionShoot :: Bool
  , inputActionMouse :: (Float, Float)
  }
  deriving (Eq, Show)

processInputState :: InputState -> InputAction
processInputState inputState = InputAction
  { inputActionMovement = normalize moveVector
  , inputActionShoot = elem (MouseButton LeftButton) (pressedKeys inputState)
  , inputActionMouse = inputStateMouse inputState
  }
  where 
    vectorIf keys f = if any (\x -> elem x keys) (pressedKeys inputState) then f else zeroVector

    moveVector = vectorIf [(SpecialKey KeyLeft),  (Char 'a')] (Vector2 (-1) 0)
        `addVec` vectorIf [(SpecialKey KeyRight), (Char 'd')] (Vector2 1 0)
        `addVec` vectorIf [(SpecialKey KeyUp),    (Char 'w')] (Vector2 0 1)
        `addVec` vectorIf [(SpecialKey KeyDown),  (Char 's')] (Vector2 0 (-1))



module Input where

import Graphics.Gloss.Interface.IO.Interact

import Types
import VectorMath
import World
import Camera

updateInputState :: InputState -> InputState
updateInputState inputState = inputState
  { pressedKeys = filter (\key -> not $ elem key (keysToRemove inputState)) (pressedKeys inputState)
  , keysToRemove = keysToRemoveOnNextFrame inputState
  , keysToRemoveOnNextFrame = []
  }

data InputAction = InputAction
  { inputActionMovement :: Vector2 Float
  , inputActionShoot :: Bool
  , inputActionRightButton :: Bool
  , inputActionMouse :: (Float, Float)
  , inputActionAbility1 :: Bool
  , inputActionAbility2 :: Bool
  , inputActionAbility3 :: Bool
  , inputActionMouseScrollUp :: Bool
  , inputActionMouseScrollDown :: Bool
  }
  deriving (Eq, Show)

processInputState :: InputState -> InputAction
processInputState inputState = InputAction
  { inputActionMovement = normalize moveVector
  , inputActionShoot = elem (MouseButton LeftButton) (pressedKeys inputState)
  , inputActionRightButton = elem (MouseButton RightButton) (pressedKeys inputState)
  , inputActionMouse = inputStateMouse inputState
  , inputActionAbility1 = elem (Char 'q') (pressedKeys inputState)
  , inputActionAbility2 = elem (Char 'e') (pressedKeys inputState)
  , inputActionAbility3 = elem (Char 'r') (pressedKeys inputState)
  , inputActionMouseScrollUp = elem (MouseButton WheelUp) (pressedKeys inputState)
  , inputActionMouseScrollDown = elem (MouseButton WheelDown) (pressedKeys inputState)
  }
  where 
    vectorIf keys v = if any (\x -> elem x keys) (pressedKeys inputState) then v else zeroVector

    moveVector = foldr (\x y -> addVec x y) zeroVector 
      [ vectorIf [(SpecialKey KeyLeft),  (Char 'a')] (Vector2 (-1) 0)
      , vectorIf [(SpecialKey KeyRight), (Char 'd')] (Vector2 1 0)
      , vectorIf [(SpecialKey KeyUp),    (Char 'w')] (Vector2 0 1)
      , vectorIf [(SpecialKey KeyDown),  (Char 's')] (Vector2 0 (-1))
      ]

getMousePositionInWorld :: World -> Position
getMousePositionInWorld w = (uncurry Vector2) (inputActionMouse $ processInputState $ worldInputState w)
  `divVec` (getCameraScale w) `addVec` getCameraPosition w


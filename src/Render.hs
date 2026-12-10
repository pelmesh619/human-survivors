module Render where

import Graphics.Gloss

import Types
import VectorMath

screenTopLeftCorner :: World -> Vector2 Float
screenTopLeftCorner w =
  let (screenX, screenY) = screenResolution w
  in Vector2 (fromIntegral (-screenX `div` 2)) (fromIntegral (screenY `div` 2))

screenTopRightCorner :: World -> Vector2 Float
screenTopRightCorner w =
  let (screenX, screenY) = screenResolution w
  in Vector2 (fromIntegral (screenX `div` 2)) (fromIntegral (screenY `div` 2))

screenBottomLeftCorner :: World -> Vector2 Float
screenBottomLeftCorner = negVec . screenTopRightCorner

screenBottomRightCorner :: World -> Vector2 Float
screenBottomRightCorner = negVec . screenTopLeftCorner

translateByVector :: Vector2 Float -> Picture -> Picture
translateByVector (Vector2 x y) = translate x y

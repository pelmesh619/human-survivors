module Render where

import Graphics.Gloss

import Types

screenTopLeftCorner :: World -> Vector2 Float
screenTopLeftCorner w =
  let (screenX, screenY) = screenResolution w
  in fmap fromIntegral ((-(screenX `div` 2)), (screenY `div` 2))

screenTopRightCorner :: World -> Vector2 Float
screenTopRightCorner w =
  let (screenX, screenY) = screenResolution w
  in fmap fromIntegral ((screenX `div` 2), (screenY `div` 2))

screenBottomLeftCorner :: World -> Vector2 Float
screenBottomLeftCorner w = negVec . screenTopRightCorner

screenBottomRightCorner :: World -> Vector2 Float
screenBottomRightCorner w = negVec . screenTopLeftCorner

translateByVector :: Vector2 Float -> Picture -> Picture
translateByVector (Vector2 x y) = translate x y

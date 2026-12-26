module VectorMath where

import Types

zeroVector :: Num a => Vector2 a
zeroVector = Vector2 0 0

addVec :: Num a => Vector2 a -> Vector2 a -> Vector2 a
addVec (Vector2 x y) (Vector2 a b) = Vector2 (x + a) (y + b)

subVec :: Num a => Vector2 a -> Vector2 a -> Vector2 a
subVec vec1 vec2 = vec1 `addVec` (negVec vec2)

mulVec :: Num a => Vector2 a -> a -> Vector2 a
mulVec (Vector2 x y) k = Vector2 (x * k) (y * k)

negVec :: Num a => Vector2 a -> Vector2 a
negVec vec = (vec `mulVec` (-1))

divVec :: Fractional a => Vector2 a -> a -> Vector2 a
divVec (Vector2 x y) k = Vector2 (x / k) (y / k)

lenVec :: Floating a => Vector2 a -> a
lenVec (Vector2 x y) = sqrt (x^2 + y^2)

normalize :: (Floating a, Eq a) => Vector2 a -> Vector2 a
normalize vec = if lenVec vec == 0 then vec else vec `divVec` (lenVec vec)

clampVec :: (Floating a, Ord a) => Vector2 a -> a -> Vector2 a
clampVec vec k = if lenVec vec <= k then vec else normalize vec `mulVec` k

vecFromAngle :: (Floating a) => a -> Vector2 a
vecFromAngle angle = Vector2 (cos angle) (sin angle)

vecToAngle :: (Floating a, Eq a) => Vector2 a -> a
vecToAngle (Vector2 x y)
  | x == 0 && y == 0 = 0
  | otherwise = 2 * atan (y / (sqrt (x * x + y * y) + x))

distance :: (Floating a) => Vector2 a -> Vector2 a -> a
distance vec1 vec2 = lenVec (vec1 `subVec` vec2)


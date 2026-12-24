module CircleCollider where

import Graphics.Gloss

import Types
import ComponentUtils
import Render
import World
import VectorMath

circleColliderComponent :: Entity -> ColliderInfo -> Component
circleColliderComponent = circleColliderComponentWithTrigger False

circleColliderComponentWithTrigger :: Bool -> Entity -> ColliderInfo -> Component
circleColliderComponentWithTrigger isTrigger entity collider = Component
  { componentEntity = entity
  , componentData = ColliderData collider isTrigger
  , componentPicture = DynamicPicture (
    \w px -> if not $ debugShowColliders $ worldDebugSettings w
      then mempty
      else
        let pos = case findTransformDataByEntity w entity of
              Just (TransformData pos _) -> pos
              _                          -> zeroVector
            radius = circleColliderRadius collider
            width = 2 * px
        in translateByVector pos $ translateByVector (circleColliderOffset collider) $ color green $
          Pictures
          [ thickCircle radius width
          , line [(-radius, 0), (radius, 0)]
          , line [(0, -radius), (0, radius)]
          ]
    )
  , componentUpdate = componentNothingUpdate
  }
rectangleColliderComponent :: Entity -> Float -> Float -> Vector2 Float -> Component
rectangleColliderComponent = rectangleColliderComponentWithTrigger False

rectangleColliderComponentWithTrigger
  :: Bool
  -> Entity
  -> Float
  -> Float
  -> Vector2 Float
  -> Component

rectangleColliderComponentWithTrigger isTrigger entity width height offset =
  Component
    { componentEntity = entity
    , componentData =
        ColliderData
          (RectangleCollider width height offset)
          isTrigger
    , componentPicture = DynamicPicture $ \w px ->
        if not (debugShowColliders $ worldDebugSettings w)
        then mempty
        else
          let pos =
                case findTransformDataByEntity w entity of
                  Just (TransformData p _) -> p
                  _ -> zeroVector
              path = rectanglePath width height
              path' = path ++ [head path]
          in translateByVector pos $
             translateByVector offset $
             color green $ thickPath (2 * px) path'
    , componentUpdate = componentNothingUpdate
    }

checkCollision
  :: ColliderInfo
  -> Vector2 Float
  -> ColliderInfo
  -> Vector2 Float
  -> Bool

checkCollision colliderA positionA colliderB positionB =
  case (colliderA, colliderB) of

    -- Circle vs Circle
    (CircleCollider radiusA offsetA, CircleCollider radiusB offsetB) ->
      let centerA = positionA `addVec` offsetA
          centerB = positionB `addVec` offsetB
          Vector2 dx dy = centerA `subVec` centerB
          radius = radiusA + radiusB
      in dx * dx + dy * dy <= radius * radius

    -- Circle vs Rectangle
    (CircleCollider radius offset, RectangleCollider width height rectOffset) ->
      collidesCircleRectangle
        (positionA `addVec` offset)
        radius
        (positionB `addVec` rectOffset)
        width
        height

    -- Rectangle vs Circle
    (RectangleCollider width height rectOffset, CircleCollider radius offset) ->
      collidesCircleRectangle
        (positionB `addVec` offset)
        radius
        (positionA `addVec` rectOffset)
        width
        height

    -- Rectangle vs Rectangle
    (RectangleCollider widthA heightA offsetA,
     RectangleCollider widthB heightB offsetB) ->

      let Vector2 ax ay = positionA `addVec` offsetA
          Vector2 bx by = positionB `addVec` offsetB

          halfWA = widthA / 2
          halfHA = heightA / 2
          halfWB = widthB / 2
          halfHB = heightB / 2

      in abs (ax - bx) <= halfWA + halfWB
         && abs (ay - by) <= halfHA + halfHB

collidesCircleRectangle
  :: Vector2 Float
  -> Float
  -> Vector2 Float
  -> Float
  -> Float
  -> Bool

collidesCircleRectangle
  (Vector2 cx cy)
  radius
  (Vector2 rx ry)
  width
  height =

    let halfW = width / 2
        halfH = height / 2

        closestX =
          max (rx - halfW) (min cx (rx + halfW))

        closestY =
          max (ry - halfH) (min cy (ry + halfH))

        dx = cx - closestX
        dy = cy - closestY

    in dx * dx + dy * dy <= radius * radius

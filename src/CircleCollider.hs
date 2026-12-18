module CircleCollider where

import Graphics.Gloss

import Types
import ComponentUtils
import Render
import World
import VectorMath

circleColliderComponent :: Entity -> CircleCollider -> Component
circleColliderComponent entity collider = Component
  { componentEntity = entity
  , componentData = CircleColliderData collider
  , componentPicture = DynamicPicture (
    \w px -> if not $ debugMenu w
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

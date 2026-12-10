module CircleCollider where

import Types
import VectorMath

circleColliderComponent :: Entity -> CircleCollider -> Component
circleColliderComponent entity collider = Component
  { componentEntity = entity
  , componentData = CircleColliderData collider
  , componentPicture = NoPicture
  , componentUpdate = \_ comp _ -> (comp, [])
  }

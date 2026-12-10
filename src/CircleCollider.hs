module CircleCollider where

import Types
import VectorMath

circleColliderComponent :: Entity -> CircleCollider -> Component
circleColliderComponent entity collider = Component
  { componentEntity = entity
  , componentData = CircleColliderData collider
  , componentPicture = mempty
  , componentUpdate = \_ comp _ -> (comp, [])
  }

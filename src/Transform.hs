module Transform where

import Types
import VectorMath

transformComponent :: Entity -> Position -> Velocity -> Component
transformComponent entity pos vel = Component
  { componentEntity = entity
  , componentData = TransformData pos vel
  , componentPicture = NoPicture
  , componentUpdate = \dt comp _ ->
    let TransformData pos vel = componentData comp
        newPosition = vel `mulVec` dt `addVec` pos
    in (comp { componentData = TransformData newPosition vel }, [])
  }


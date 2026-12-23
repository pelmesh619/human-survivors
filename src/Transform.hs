module Transform where

import ComponentUtils (componentNothingUpdate)
import Types

transformComponent :: Entity -> Position -> Velocity -> Component
transformComponent entity pos vel =
  Component
    { componentEntity = entity,
      componentData = TransformData pos vel,
      componentPicture = NoPicture,
      componentUpdate = componentNothingUpdate
    }

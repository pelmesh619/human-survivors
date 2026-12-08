module Camera where

import Types
import VectorMath
import World

followingCameraComponent :: Entity -> Entity -> Component
followingCameraComponent camera toFollow = Component
  { componentEntity = camera
  , componentData = EntityData toFollow
  , componentPicture = mempty
  , componentUpdate = followingCameraUpdate
  }

followingCameraUpdate dt comp w =
  let EntityData toFollow = componentData comp
      Just toFollowComponent = findTransformByEntity w toFollow
      TransformData positionToFollow _ = componentData toFollowComponent
    in (comp, [CustomAction (\w -> w { worldComponents = map (\c -> 
            if componentEntity c == componentEntity comp then case componentData c of
              (TransformData pos _) -> c { componentData = TransformData pos ((positionToFollow `subVec` pos) `divVec` 0.5) }
              _ -> c
            else c) (worldComponents w) } )])

getCameraPosition :: World -> Position
getCameraPosition world = 
  let Just (TransformData position _) = findComponentDataByEntity world (activeCamera world) TransformData
    in position

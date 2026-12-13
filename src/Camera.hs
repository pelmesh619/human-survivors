module Camera where

import Types
import VectorMath
import World

followingCameraComponent :: Entity -> Entity -> Component
followingCameraComponent camera toFollow = Component
  { componentEntity = camera
  , componentData = StoreEntityData toFollow
  , componentPicture = NoPicture
  , componentUpdate = followingCameraUpdate
  }

followingCameraUpdate dt comp world =
  let StoreEntityData toFollow = componentData comp
      Just (TransformData positionToFollow _) = findComponentDataByEntity world toFollow TransformData
    in (comp, [CustomAction (\w -> changeComponentDataByEntity w (componentEntity comp) TransformData 
      (\(TransformData pos _) -> TransformData pos ((positionToFollow `subVec` pos) `divVec` 0.5)))
    ])

getCameraPosition :: World -> Position
getCameraPosition world = 
  let Just (TransformData position _) = findComponentDataByEntity world (activeCamera world) TransformData
    in position

getCameraScale :: World -> Float
getCameraScale world = 
  let Just (CameraData { cameraScale = cs }) = findComponentDataByEntity world (activeCamera world) CameraData
    in cs

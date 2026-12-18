module Camera where

import Graphics.Gloss

import Types
import VectorMath
import World
import Constants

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

getInterfaceScale :: World -> Float
getInterfaceScale world = let (w, h) = screenResolution world
  in min (fromIntegral w) (fromIntegral h) * interfaceScaleBaseline

interfaceScale :: World -> Picture -> Picture
interfaceScale w pic = let s = getInterfaceScale w in scale s s pic

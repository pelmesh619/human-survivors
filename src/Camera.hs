module Camera where

import Data.List (find)

import Graphics.Gloss

import Types
import VectorMath
import World
import Constants
import ComponentUtils
import Input
import VectorMath
import Render
import Transform
import qualified Data.Map.Strict as Map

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
  let Just (TransformData position _) = findComponentDataByEntity world (worldActiveCamera world) TransformData
    in position

getCameraScale :: World -> Float
getCameraScale world = 
  let Just (CameraData { cameraScale = cs }) = findComponentDataByEntity world (worldActiveCamera world) CameraData
    in cs

getMousePositionInWorld :: World -> Position
getMousePositionInWorld w = (uncurry Vector2) (inputActionMouse $ processInputState $ worldInputState w)
  `divVec` (getCameraScale w) `addVec` getCameraPosition w

getInterfaceScale :: World -> Float
getInterfaceScale world = let (w, h) = screenResolution world
  in min (fromIntegral w) (fromIntegral h) * interfaceScaleBaseline

interfaceScale :: World -> Picture -> Picture
interfaceScale w pic = let s = getInterfaceScale w in scale s s pic

cameraScrollScriptComponent :: Entity -> Component
cameraScrollScriptComponent cameraEntity =
  Component
  cameraEntity
  ( ScriptData
    "Camera Scroll Script"
    Map.empty
    (ComponentScript (\dt comp ed world ->
      let cameraComponent = find (hasComponentData CameraData) (entityComponents ed)
          processedInput = processInputState $ worldInputState world
      in case cameraComponent of
        Just (c@Component { componentData = cd@(CameraData _ scale) }) ->
          let newScale = scale * if inputActionMouseScrollUp processedInput
                                  then 1.1
                                  else if inputActionMouseScrollDown processedInput
                                  then 1 / 1.1
                                  else 1
          in (ed
              { entityComponents =
                  replaceComponent c (c { componentData = cd { cameraScale = newScale } })
                    (entityComponents ed)
              }, [])
        _ -> (ed, [])
    ))
  )
  NoPicture
  componentNothingUpdate

cameraRenderComponent :: Entity -> String -> Component
cameraRenderComponent entity spriteName = Component
  { componentEntity = entity
  , componentData = RenderData "Camera" 1000 False
  , componentPicture = DynamicPicture (
    \w _ ->
      if not $ debugMenu w
      then mempty
      else
        let Just (TransformData pos _) = findTransformDataByEntity w entity
        in case getSprite w spriteName of
          Just pic -> translateByVector pos $ pic
          Nothing  -> mempty
    )
  , componentUpdate = componentNothingUpdate
  }

cameraEntityData :: Entity -> Entity -> EntityData
cameraEntityData entity playerEntity = EntityData
  { entityEntity = entity
  , entityTags = ["Camera"]
  , entityComponents =
    [ transformComponent entity (Vector2 0 0) (Vector2 0 0)
    , followingCameraComponent entity playerEntity
    , Component entity (CameraData (LayerFilter (\_ -> True)) mainCameraScale) NoPicture componentNothingUpdate
    , cameraRenderComponent entity "camera"
    , cameraScrollScriptComponent entity
    ]
  }

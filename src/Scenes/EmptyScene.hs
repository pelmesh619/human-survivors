module Scenes.EmptyScene where

import Types
import World

import UI.UI
import Player
import Camera

emptyScene :: Scene
emptyScene =
  let playerEntity = (Entity 1 "Player")
      cameraEntity = (Entity 2 "Camera")
      uiEntity = (Entity 3 "UI")
  in Scene
    [ playerEntityData playerEntity
    , cameraEntityData cameraEntity playerEntity
    , uiEntityData uiEntity playerEntity
    ]
    playerEntity
    cameraEntity
    (\w _ -> w)


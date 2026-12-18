module Weapons.Pistol where

import System.Random (randomIO, randomRIO)

import Graphics.Gloss

import Types
import World
import Input
import Render
import VectorMath
import Update
import Transform

pistolComponent :: Entity -> Float -> Component
pistolComponent entity timer = Component
  { componentEntity = entity
  , componentData = CooldownData timer 0
  , componentPicture = NoPicture
  , componentUpdate = updatePistolTimeComponent
  }

updatePistolTimeComponent dt comp w =
  let (CooldownData duration cooldown) = componentData comp
      isShot = inputActionShoot $ processInputState $ worldInputState w
  in 
    (comp { componentData = CooldownData duration (if cooldown > 0 then cooldown - dt else if isShot then duration else 0) }
    , if cooldown <= 0 && isShot then 
      [ CustomAction
          (\w ->
            let bulletEntity = Entity (fromIntegral $ worldEntityCounter w + 1) "Bullet"
                shootVector = getMousePositionInWorld w `subVec` (playerPosition $ player w)

            in shootBullet w bulletEntity shootVector)
      ] else []
    )

shootBullet :: World -> Entity -> Vector2 Float -> World
shootBullet w bulletEntity shootVector =
  addComponents w 
    [ transformComponent bulletEntity (playerPosition $ player w) ((normalize shootVector) `mulVec` 600)
    , limitedTimeComponent bulletEntity 10
    , circleRenderComponent bulletEntity (\w -> greyN $ sin $ realToFrac $ timePassed w) 10
    ]
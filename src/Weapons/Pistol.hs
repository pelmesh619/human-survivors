module Weapons.Pistol where

import System.Random (randomIO, randomRIO)

import Graphics.Gloss

import Types
import World
import Input
import Camera
import Render
import VectorMath
import Update
import Transform
import ComponentUtils
import CircleCollider

pistolComponent :: Entity -> Float -> Component
pistolComponent entity timer = Component
  { componentEntity = entity
  , componentData = ScriptData (CooldownData timer 0) (ComponentScript updatePistolTimeComponent)
  , componentPicture = NoPicture
  , componentUpdate = componentNothingUpdate
  }

updatePistolTimeComponent dt comp ed w =
  let sd@(ScriptData (CooldownData duration cooldown) f) = componentData comp
      isShot = inputActionShoot $ processInputState $ worldInputState w
      newCooldown = CooldownData duration (if cooldown > 0 then cooldown - dt else if isShot then duration else 0)
      newEd = ed
        { entityComponents =
            replaceComponent comp (comp { componentData = sd { scriptAdditionalData = newCooldown } })
              (entityComponents ed)
        }
  in
    (newEd
    , if cooldown <= 0 && isShot then 
      [ CustomAction
          (\w ->
            let bulletEntity = Entity (fromIntegral $ worldEntityCounter w + 1) "Bullet"
                shootVector = getMousePositionInWorld w `subVec` (playerPosition $ worldPlayer w)

            in shootBullet w bulletEntity shootVector)
      ] else []
    )

shootBullet :: World -> Entity -> Vector2 Float -> World
shootBullet w bulletEntity shootVector =
  addComponents w 
    [ transformComponent bulletEntity (playerPosition $ worldPlayer w) ((normalize shootVector) `mulVec` 600)
    , limitedTimeComponent bulletEntity 10
    , circleRenderComponent bulletEntity (\_ -> yellow) 10
    , circleColliderComponent bulletEntity (CircleCollider 10 zeroVector)
    ]
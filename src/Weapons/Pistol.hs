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
import ScriptHelpers (cooldownScriptDataConstructor, cooldownScriptDataExtractor)

pistolComponent :: Entity -> Float -> Component
pistolComponent entity timer = Component
  { componentEntity = entity
  , componentData = ScriptData "Pistol Script" (cooldownScriptDataConstructor 0 timer) (ComponentScript updatePistolTimeComponent)
  , componentPicture = NoPicture
  , componentUpdate = componentNothingUpdate
  }

updatePistolTimeComponent :: Float -> Component -> EntityData -> World -> (EntityData, [WorldEvent])
updatePistolTimeComponent dt comp ed w =
  let sd@(ScriptData _ scriptVars _) = componentData comp
      (cooldown, duration) = cooldownScriptDataExtractor scriptVars
      isShot = inputActionShoot $ processInputState $ worldInputState w
      newCooldown = cooldownScriptDataConstructor (if cooldown > 0 then cooldown - dt else if isShot then duration else 0) duration
      newEd = ed
        { entityComponents =
            replaceComponent comp (comp { componentData = sd { scriptVariables = newCooldown } })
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
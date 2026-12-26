module Weapons.Pistol where

import Camera (getMousePositionInWorld)
import CircleCollider
import ComponentUtils
import Graphics.Gloss
import Input
import Render
import ScriptHelpers (cooldownScriptDataConstructor, cooldownScriptDataExtractor)
import Transform
import Types
import Update.Update
import VectorMath
import World

pistolComponent :: Entity -> Float -> Component
pistolComponent entity timer =
  Component
    { componentEntity = entity,
      componentData = ScriptData "Pistol Script" (cooldownScriptDataConstructor 0 timer) (ComponentScript updatePistolTimeComponent),
      componentPicture = NoPicture,
      componentUpdate = componentNothingUpdate
    }

updatePistolTimeComponent :: Float -> Component -> EntityData -> World -> (EntityData, [WorldEvent])
updatePistolTimeComponent dt comp ed w =
  let sd@(ScriptData _ scriptVars _) = componentData comp
      (cooldown, duration) = cooldownScriptDataExtractor scriptVars
      isShot = inputActionShoot $ processInputState $ worldInputState w
      newCooldown = cooldownScriptDataConstructor (if cooldown > 0 then cooldown - dt else if isShot then duration else 0) duration
      newEd =
        ed
          { entityComponents =
              replaceComponent
                comp
                (comp {componentData = sd {scriptVariables = newCooldown}})
                (entityComponents ed)
          }
   in ( newEd,
        if cooldown <= 0 && isShot
          then
            [ CustomAction
                ( \w ->
                    let bulletEntity = Entity (fromIntegral $ worldEntityCounter w + 1) "Bullet"
                        shootVector = getMousePositionInWorld w `subVec` (playerPosition $ worldPlayer w)
                     in shootBullet w bulletEntity shootVector
                )
            ]
          else []
      )

shootBullet :: World -> Entity -> Vector2 Float -> World
shootBullet w bulletEntity shootVector =
  addComponents
    w
    [ transformComponent bulletEntity (playerPosition $ worldPlayer w) ((normalize shootVector) `mulVec` 600),
      limitedTimeComponent bulletEntity 10,
      spriteRenderComponentWithPost bulletEntity "bullet" (rotate (-vecToAngle shootVector / pi * 180)),
      Component bulletEntity (ProjectileData 25) NoPicture componentNothingUpdate,
      circleColliderComponentWithTrigger True bulletEntity (CircleCollider 5 zeroVector)
    ]

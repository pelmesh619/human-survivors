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
      [ CustomActionIO
          (\w -> do
            angle <- randomRIO (0.0, 2 * pi :: Float)
            let bulletEntityName = Entity (fromIntegral $ worldEntityCounter w + 1) "Bullet"
                shootVector = getMousePositionInWorld w `subVec` (playerPosition $ player w)

            return $ addComponents w 
              [ transformComponent bulletEntityName (playerPosition $ player w) ((normalize shootVector) `mulVec` 600)
              , limitedTimeComponent bulletEntityName 10
              , circleRenderComponent bulletEntityName (\w -> greyN $ sin $ realToFrac $ timePassed w) 10
              ])
      ] else []
    )
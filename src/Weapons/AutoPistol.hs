module Weapons.AutoPistol where

import Data.List (find, sortOn)

import Types
import World
import Weapons.Pistol
import VectorMath
import Input
import ComponentUtils

autoPistolComponent :: Entity -> Float -> Component
autoPistolComponent entity timer = Component
  { componentEntity = entity
  , componentData = CooldownData timer 0
  , componentPicture = NoPicture
  , componentUpdate = updateAutoPistolTimeComponent
  }

updateAutoPistolTimeComponent dt comp w =
  let (CooldownData duration cooldown) = componentData comp
  in 
    (comp { componentData = CooldownData duration (if cooldown > 0 then cooldown - dt else duration) }
    , if cooldown <= 0 then 
      [ CustomActionIO
          (\w -> do
            let bulletEntity = Entity (fromIntegral $ worldEntityCounter w + 1) "Bullet"
                playerPos = playerPosition $ player w
                enemies = sortOn (\(ed, Just (Component { componentData = (TransformData pos _) })) -> distance playerPos pos)
                        $ map (\ed -> (ed, find (hasComponentData TransformData) (entityComponents ed)))
                        $ filter (\ed -> any (hasComponentData TransformData) (entityComponents ed))
                        $ findEntitiesByTag w "Enemy"

                shootVector = chooseEnemyPos enemies `subVec` playerPos

            return $ if length enemies > 0 then shootBullet w bulletEntity shootVector else w)
      ] else []
    )
  where
    chooseEnemyPos ((ed, Just (Component { componentData = (TransformData pos _) })):_) = pos
    chooseEnemyPos _ = zeroVector

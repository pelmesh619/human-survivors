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
                playerPos = playerPosition $ worldPlayer w
                closestEnemy = selectClosestEnemy playerPos Nothing
                        $ map (\ed -> find (hasComponentData TransformData) (entityComponents ed))
                        $ findEntitiesByTag w "Enemy"

                shootVector = chooseEnemyPos closestEnemy `subVec` playerPos

            return $ if closestEnemy /= Nothing then shootBullet w bulletEntity shootVector else w)
      ] else []
    )
  where
    chooseEnemyPos (Just pos) = pos
    chooseEnemyPos _ = zeroVector

    selectClosestEnemy :: Vector2 Float -> Maybe (Vector2 Float) -> [Maybe Component] -> Maybe (Vector2 Float)
    selectClosestEnemy playerPos Nothing ((Just (Component { componentData = (TransformData pos _) })):enemies) =
      selectClosestEnemy playerPos (Just pos) enemies
    selectClosestEnemy playerPos (Just closest) ((Just (Component { componentData = (TransformData pos _) })):enemies) = 
      let d = distance playerPos pos
          c = if d < (lenVec closest) then Just pos else Just closest
      in selectClosestEnemy playerPos c enemies
    selectClosestEnemy _ closest _ = closest


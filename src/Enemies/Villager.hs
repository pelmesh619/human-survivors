module Enemies.Villager where

import Graphics.Gloss

import Enemies.Enemy
import Types
import VectorMath
import World
import Render
import ComponentUtils
import CircleCollider
import Constants

villagerAIComponent :: Entity -> Float -> Component
villagerAIComponent entity speed = Component
  { componentEntity = entity
  , componentData = NoData
  , componentPicture = NoPicture
  , componentUpdate = updateVillagerAI speed
  }

updateVillagerAI :: Float -> Float -> Component -> World -> (Component, [WorldEvent])
updateVillagerAI speed dt comp w =
  let Just (TransformData enemyPos _) =
        findTransformDataByEntity w (componentEntity comp)

      playerPos = playerPosition $ worldPlayer w

      direction = playerPos `subVec` enemyPos
      distance = lenVec direction

      moveDirection
        | distance < 120 = normalize (enemyPos `subVec` playerPos)
        | distance < 125 = zeroVector
        | otherwise = normalize direction

      velocity = moveDirection `mulVec` speed

  in (comp, [
      CustomAction $ \world ->
        changeComponentDataByEntity world (componentEntity comp) TransformData (\(TransformData pos _) -> TransformData pos velocity)
    ])


villagerMovementComponent :: Entity -> Position -> Component
villagerMovementComponent entity position = Component
  { componentEntity = entity
  , componentData = TransformData position (Vector2 0 0)
  , componentPicture = NoPicture
  , componentUpdate = \dt comp w ->
      let TransformData pos vel = componentData comp
          newPos = pos `addVec` (vel `mulVec` dt)
      in
        (comp { componentData = TransformData newPos vel }, [])
  }


villagerRenderComponent :: Entity -> Component
villagerRenderComponent entity = Component
  { componentEntity = entity
  , componentData = RenderData "Villager" 2 False
  , componentPicture = DynamicPicture (
    \w _ ->
      let Just (TransformData pos _) = findTransformDataByEntity w entity
      in case getSprite w "villager" of
          Just pic -> translateByVector pos $ scale (fromIntegral $ playerDirection $ worldPlayer w) 1 $ pic
          Nothing  -> mempty
    )
  , componentUpdate = componentNothingUpdate
  }



spawnVillager :: World -> Position -> World
spawnVillager w pos =
  let entity = Entity
        (fromIntegral $ worldEntityCounter w + 1)
        "Villager"

  in addEntity w EntityData
    { entityEntity = entity
    , entityComponents = 
      [ villagerMovementComponent entity pos
      , let eid = entityId entity `mod` 4
        in if eid == 0
          then villagerAIComponent entity 100
          else if eid == 1
          then villagerAI entity
          else if eid == 1
          then guardAI entity
          else stupidAI entity
      , villagerRenderComponent entity
      , Component entity (HealthData 25 25 OnDeathDestroy) NoPicture componentNothingUpdate
      , circleColliderComponent entity (CircleCollider 12 zeroVector)
      ]
    , entityTags = [enemyTag]
    }


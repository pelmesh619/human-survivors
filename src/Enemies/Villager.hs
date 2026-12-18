module Enemies.Villager where

import Graphics.Gloss

import Enemies.Enemy
import Types
import VectorMath
import World
import Render
import ComponentUtils
import CircleCollider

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

      playerPos = playerPosition $ player w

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
  , componentPicture = NoPicture
  , componentUpdate = \_ comp w ->
      let Just (TransformData pos _) =
            findTransformDataByEntity w entity

          picture =
            translateByVector pos $
              pictures
                [ color (makeColor 0.65 0.25 0.2 1) $
                    circleSolid 12
                , translate 0 (-10) $
                    color white $
                    rectangleSolid 18 14
                ]

      in (comp { componentPicture = StaticPicture picture }, [])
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
      , Component entity (HealthData 25 25) NoPicture componentNothingUpdate
      , circleColliderComponent entity (CircleCollider 12 zeroVector)
      ]
    , entityTags = [enemyTag]
    }


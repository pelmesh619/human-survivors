module Scenes.LevelFirstScene where

import Abilities.BloodExplosion
import Camera
import CircleCollider
import ComponentUtils
import Enemies.Villager
import Graphics.Gloss
import Input
import Render
import Scenes.EmptyScene
import Transform
import Types
import UI.UI
import VectorMath
import Weapons.Pistol
import World

levelFirstScene :: Scene
levelFirstScene =
  sceneBasedOn
    emptyScene
    ( \scene ->
        let playerEntity = scenePlayerEntity scene
            uiEntity = (Entity 3 "UI")
         in [ cameraEntityData (Entity 11 "Camera 2") (Entity 8 "Wall"),
              uiEntityData uiEntity playerEntity
            ]
    )
    ( \world scene ->
        let playerEntity = scenePlayerEntity scene
            lootboxEntity = (Entity 9 "Lootbox")
            wall1 = (Entity 6 "Wall")
            wall2 = (Entity 7 "Wall")
            wall3 = (Entity 8 "Wall")
            grid = (Entity 4 "Grid")
         in addComponents
              world
              [ gridRenderComponent grid,
                pistolComponent playerEntity 0.5,
                targetMovementComponent wall3 (Vector2 0 150) (Vector2 70 150),
                targetRenderComponent wall3,
                rectangleColliderComponent wall3 60 20 zeroVector,
                targetMovementComponent wall1 (Vector2 0 150) (Vector2 150 0),
                targetRenderComponent wall1,
                rectangleColliderComponent wall1 60 20 zeroVector,
                targetMovementComponent wall2 (Vector2 0 150) (Vector2 150 70),
                targetRenderComponent wall2,
                rectangleColliderComponent wall2 60 20 zeroVector,
                transformComponent lootboxEntity (Vector2 0 100) zeroVector,
                lootboxRenderComponent lootboxEntity,
                spawnVillagerButtonComponent playerEntity,
                bloodExplosionComponent playerEntity
              ]
    )

targetRenderComponent :: Entity -> Component
targetRenderComponent entity =
  Component
    { componentEntity = entity,
      componentData = RenderData "Wall" 0 False,
      componentPicture = NoPicture,
      componentUpdate =
        ( \_ comp w ->
            let Just (TransformData pos _) = findTransformDataByEntity w entity
             in (comp {componentPicture = StaticPicture $ translateByVector pos $ color rose $ rectangleSolid 60 20}, [])
        )
    }

targetMovementComponent :: Entity -> Position -> Velocity -> Component
targetMovementComponent entity position velocity =
  Component
    { componentEntity = entity,
      componentData = TransformData position velocity,
      componentPicture = NoPicture,
      componentUpdate =
        ( \dt comp w ->
            let TransformData pos@(Vector2 x y) vel@(Vector2 vx vy) = componentData comp
                (nx, nvx)
                  | x > 250 = (250, -abs vx)
                  | x < -250 = (-250, abs vx)
                  | otherwise = (x, vx)
                (ny, nvy)
                  | y > 250 = (250, -abs vy)
                  | y < -250 = (-250, abs vy)
                  | otherwise = (y, vy)

                newComp = comp {componentData = TransformData (Vector2 nx ny) (Vector2 nvx nvy)}
             in (newComp, [])
        )
    }

spawnVillagerButtonComponent :: Entity -> Component
spawnVillagerButtonComponent entity =
  Component
    { componentEntity = entity,
      componentData = CooldownData 0.1 0,
      componentPicture = NoPicture,
      componentUpdate = updateSpawnVillagerButtonComponent
    }

updateSpawnVillagerButtonComponent dt comp w =
  let (CooldownData duration cooldown) = componentData comp
      isShot = inputActionRightButton $ processInputState $ worldInputState w
   in ( comp {componentData = CooldownData duration (if cooldown > 0 then cooldown - dt else if isShot then duration else 0)},
        if cooldown <= 0 && isShot then [CustomAction (\w -> spawnVillager w (getMousePositionInWorld w))] else []
      )

lootboxRenderComponent :: Entity -> Component
lootboxRenderComponent entity =
  Component
    { componentEntity = entity,
      componentData = RenderData "Object" 1 False,
      componentPicture = DynamicPicture $ \world _ ->
        case findTransformDataByEntity world entity of
          Just (TransformData position _) ->
            translateByVector position $
              Pictures
                [ color (makeColor 0.4 0.2 0.08 1) $ rectangleSolid 40 34,
                  color (makeColor 0.8 0.55 0.2 1) $ rectangleSolid 8 38,
                  translate 0 8 $ color (makeColor 0.95 0.75 0.3 1) $ rectangleSolid 14 10
                ]
          _ -> mempty,
      componentUpdate = componentNothingUpdate
    }

module Scenes.LevelFirstScene where

import Abilities.BloodExplosion
import Camera
import CircleCollider
import ComponentUtils
import Constants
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
            wall1 = (Entity 6 "Wall")
            wall2 = (Entity 7 "Wall")
            wall3 = (Entity 8 "Wall")
            wall4 = (Entity 11 "Wall")
            wall5 = (Entity 12 "Wall")
            wall6 = (Entity 13 "Wall")
            wall7 = (Entity 14 "Wall")
         in [ cameraEntityData (Entity 11 "Camera 2") (Entity 8 "Wall"),
              uiEntityData uiEntity playerEntity,
              wallEntityData wall1 (60, 20) (Vector2 0 150) (Vector2 150 0),
              wallEntityData wall2 (60, 20) (Vector2 0 150) (Vector2 150 70),
              wallEntityData wall3 (60, 20) (Vector2 0 150) (Vector2 70 150),
              wallEntityData wall4 (520, 20) (Vector2 0 260) zeroVector,
              wallEntityData wall5 (520, 20) (Vector2 0 (-260)) zeroVector,
              wallEntityData wall6 (20, 520) (Vector2 260 0) zeroVector,
              wallEntityData wall7 (20, 520) (Vector2 (-260) 0) zeroVector
            ]
    )
    ( \world scene ->
        let playerEntity = scenePlayerEntity scene
            lootboxEntity = (Entity 9 "Lootbox")
            grid = (Entity 4 "Grid")
         in addComponents
              world
              [ gridRenderComponent grid,
                pistolComponent playerEntity 0.5,
                transformComponent lootboxEntity (Vector2 0 100) zeroVector,
                lootboxRenderComponent lootboxEntity,
                spawnVillagerButtonComponent playerEntity,
                bloodExplosionComponent playerEntity
              ]
    )

wallEntityData :: Entity -> (Float, Float) -> Position -> Velocity -> EntityData
wallEntityData entity (width, height) position velocity =
  EntityData
    { entityEntity = entity,
      entityTags = [wallTag],
      entityComponents =
        [ targetMovementComponent entity position velocity,
          targetRenderComponent entity width height,
          rectangleColliderComponent entity width height zeroVector,
          unstoppableComponent entity
        ]
    }

unstoppableComponent :: Entity -> Component
unstoppableComponent entity =
  Component entity UnstoppableData NoPicture componentNothingUpdate

targetRenderComponent :: Entity -> Float -> Float -> Component
targetRenderComponent entity width height =
  Component
    { componentEntity = entity,
      componentData = RenderData "Wall" 0 False,
      componentPicture = NoPicture,
      componentUpdate =
        ( \_ comp w ->
            let Just (TransformData pos _) = findTransformDataByEntity w entity
             in (comp {componentPicture = StaticPicture $ translateByVector pos $ color rose $ rectangleSolid width height}, [])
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

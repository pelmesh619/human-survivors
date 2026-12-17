module Abilities.BloodExplosion where

import Data.List (find)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map

import Graphics.Gloss

import Types
import World
import Input
import Update
import VectorMath
import ComponentUtils
import Render
import Enemies.Enemy
import Utils.Utils

bloodExplosionComponent :: Entity -> Component
bloodExplosionComponent entity =
  Component
    { componentEntity = entity
    , componentData =
        ScriptData
          (CooldownData 5 0)
          (ComponentScript bloodExplosionUpdate)
    , componentPicture = NoPicture
    , componentUpdate = componentNothingUpdate
    }

bloodExplosionUpdate
  :: Float
  -> Component
  -> EntityData
  -> World
  -> (EntityData, [WorldEvent])

bloodExplosionUpdate dt comp ed world =
  case componentData comp of
    ScriptData (CooldownData duration remaining) _ ->

      let newRemaining = max 0 (remaining - dt)

          isPressed = inputActionAbility1 $ processInputState $ worldInputState world

          canActivate = newRemaining <= 0

          newCooldown =
            if isPressed && canActivate
            then duration
            else newRemaining

          newComp =
            comp
              { componentData =
                  ScriptData
                    (CooldownData duration newCooldown)
                    (ComponentScript bloodExplosionUpdate)
              }

          newEd =
            ed
              { entityComponents =
                  replaceComponent comp newComp
                    (entityComponents ed)
              }

          events =
            if isPressed && canActivate
            then [CustomActionIO bloodExplosion, CustomAction (
                let e = (Entity (-2) "Ability1")
                in \w -> addComponents w
                  [ Component
                    { componentEntity = e
                    , componentData = RenderData "Object" 0 True
                    , componentPicture = StaticPicture $ translate 100 100 $ circleSolid 20
                    , componentUpdate = componentNothingUpdate}
                  , Component
                    { componentEntity = e
                    , componentData = LifetimeData 2
                    , componentPicture = NoPicture
                    , componentUpdate = componentNothingUpdate}
                  ]
                )]
            else []

      in (newEd, events)

    _ -> (ed, [])

bloodExplosion :: World -> IO World
bloodExplosion world = do
  let origin = playerPosition (player world)

      affectEntity ed =
        if isEnemy ed
        then
          case find
            (hasComponentData TransformData)
            (entityComponents ed) of

            Just transformComp ->
              case componentData transformComp of
                TransformData pos velocity ->

                  let direction = normalize (pos `subVec` origin)
                      distance = lenVec (pos `subVec` origin)

                  in
                    if distance <= 150
                    then
                      let newVelocity =
                            direction `mulVec` 400

                          newTransform =
                            transformComp
                              { componentData =
                                  TransformData pos newVelocity
                              }

                          newComponents =
                            map
                              (\c ->
                                if hasComponentData TransformData c
                                then newTransform
                                else c)
                              (entityComponents ed)

                          damagedComponents =
                            map
                              (\c ->
                                case componentData c of
                                  HealthData hp totalHp ->
                                    c { componentData =
                                          HealthData (max 0 (hp - 30)) totalHp }
                                  _ -> c)
                              newComponents

                      in (ed { entityComponents = damagedComponents }, 1)

                    else (ed, 0)

                _ -> (ed, 0)

            Nothing -> (ed, 0)

        else (ed, 0)

  let (entities, damagedEnemies) = unzipMap $ (Map.map affectEntity (worldEntityComponents world))

  return $ spawnExplosionVisual origin $ changeComponentDataByEntity world
    { worldEntityComponents = entities, worldScore = worldScore world + sum (Map.elems damagedEnemies)
    } (playerEntityId $ player world) HealthData (\(HealthData hp totalHp) -> HealthData (min (hp + 5) totalHp) totalHp)


explosionRenderComponent
  :: Entity
  -> Position
  -> Float
  -> Float
  -> Component

explosionRenderComponent entity origin duration maxRadius =
  Component
    { componentEntity = entity

    , componentData = RenderData "Effects" 20 False

    , componentPicture = DynamicPicture $ \world _ ->
        case Map.lookup entity (worldEntityComponents world) of
          Nothing -> mempty

          Just ed ->
            case find
              (hasComponentData LifetimeData)
              (entityComponents ed) of

              Just lifetimeComp ->
                case componentData lifetimeComp of
                  LifetimeData remaining ->

                    let progress =
                          max 0 (min 1 (1 - remaining / duration))

                        radius = 10 + maxRadius * progress
                        alpha = 1 - progress

                        innerColor =
                          makeColor 0.9 0.05 0.1 (0.2 * alpha)

                        outerColor =
                          makeColor 1 0.3 0.15 alpha

                        picture =
                          translateByVector origin $
                            Pictures
                              [ color innerColor $
                                  circleSolid radius

                              , color outerColor $
                                  thickCircle radius 5
                              ]

                    in picture

                  _ -> mempty

              Nothing -> mempty

    , componentUpdate = componentNothingUpdate
    }

spawnExplosionVisual :: Position -> World -> World
spawnExplosionVisual position world =
  let entity =
        Entity
          (fromIntegral (worldEntityCounter world + 1))
          "Explosion"

      duration = 0.35

  in addComponents world
      [ Component
          entity
          (LifetimeData duration)
          NoPicture
          componentNothingUpdate

      , explosionRenderComponent
          entity
          position
          duration
          150
      ]


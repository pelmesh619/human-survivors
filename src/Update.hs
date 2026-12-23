module Update where

import Data.List (find)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map

import Types
import VectorMath
import World
import ComponentUtils
import CircleCollider

updateAISystem :: Float -> World -> IO World
updateAISystem _ w =
  return $ w
    { worldEntityComponents =
        Map.mapWithKey updateEntity (worldEntityComponents w)
    }
  where
    targetPosition = playerPosition (worldPlayer w)

    updateEntity _ entityData =
      let components = entityComponents entityData in
      case (find isAI components, find isTransform components) of
        (Just aiComp, Just transformComp) ->
          let AIData behavior speed = componentData aiComp
              TransformData position velocity = componentData transformComp

              direction = targetPosition `subVec` position

              normalizedDirection = normalizeSafe direction

              newVelocity =
                case behavior of
                  ChasePlayer ->
                    normalizedDirection `mulVec` speed

                  FleePlayer ->
                    negVec normalizedDirection `mulVec` speed

                  StandStill ->
                    Vector2 0 0

          in entityData { entityComponents = updateTransformVelocity newVelocity components }

        _ -> entityData

    isAI Component
      { componentData = AIData _ _
      } = True
    isAI _ = False

    isTransform Component
      { componentData = TransformData _ _
      } = True
    isTransform _ = False

    updateTransformVelocity velocity components =
      case break isTransform components of
        (before, comp : after) ->
          before ++
            [comp
              { componentData =
                  case componentData comp of
                    TransformData position _ ->
                      TransformData position velocity
                    other -> other
              }
            ] ++ after

        _ -> components

    normalizeSafe (Vector2 x y) =
      let len = sqrt (x * x + y * y)
      in if len < 0.0001
           then Vector2 0 0
           else Vector2 (x / len) (y / len)

handleWorldEvents :: IO World -> [WorldEvent] -> IO World
handleWorldEvents w [] = w
handleWorldEvents w (event:events) = handleWorldEvents (w >>= (handleWorldEvent event)) events


updateCollisionSystem :: Float -> World -> IO World
updateCollisionSystem _ w =
  case getPlayerCollider w of
    Nothing -> return w

    Just (playerCollider, playerPos) -> do
      let results =
            Map.mapWithKey
              (checkEntity playerCollider playerPos)
              (worldEntityComponents w)

          updatedComponents = Map.map fst results

          events = concatMap snd (Map.elems results)

          newWorld = w
            { worldEntityComponents = updatedComponents }

      handleWorldEvents (return newWorld) events

  where
    playerEntity = playerEntityId $ worldPlayer w

    getPlayerCollider world =
      case Map.lookup (playerEntity) (worldEntityComponents world) of
        Nothing -> Nothing

        Just entityData ->
          let components = entityComponents entityData
          in case (find isCollider components, find isTransform components) of
               ( Just Component
                   { componentData = ColliderData collider _
                   }
                 , Just Component
                   { componentData = TransformData position _
                   }
                 ) -> Just (collider, position)

               _ -> Nothing

    checkEntity playerCollider playerPos entity entityData
      | entity == playerEntity =
          (entityData, [])

      | otherwise =
          let components = entityComponents entityData
          in case (find isCollider components, find isTransform components) of
               ( Just colliderComp
                 , Just transformComp
                 ) ->
                   let ColliderData collider _ =
                         componentData colliderComp

                       TransformData position _ =
                         componentData transformComp

                       colliding =
                         checkCollision
                           collider
                           position
                           playerCollider
                           playerPos

                       wasColliding =
                         getCollisionState components

                       newComponents =
                         setCollisionState colliding entity components

                       events =
                         if colliding && not wasColliding
                           then [PlayerHit entity]
                           else []

                   in (entityData { entityComponents = newComponents }, events)

               _ -> (entityData, [])

    isCollider Component
      { componentData = ColliderData _ _
      } = True
    isCollider _ = False

    isTransform Component
      { componentData = TransformData _ _
      } = True
    isTransform _ = False

    getCollisionState components =
      case find isCollisionState components of
        Just Component
          { componentData = CollisionStateData state
          } -> state

        _ -> False

    isCollisionState Component
      { componentData = CollisionStateData _
      } = True
    isCollisionState _ = False

    setCollisionState state entity components =
      case break isCollisionState components of
        (before, comp : after) ->
          before ++
            [comp { componentData = CollisionStateData state }]
            ++ after

        _ ->
          components ++
            [ Component
                entity
                (CollisionStateData state)
                NoPicture
                componentNothingUpdate
            ]

updateLifetimeSystem :: Float -> World -> IO World
updateLifetimeSystem dt w = do
  let updatedComponents =
        Map.map (\ed -> ed { entityComponents = map updateLifetime $ entityComponents ed }) (worldEntityComponents w)

      expiredEntities =
        [ entity
        | (entity, entityData) <- Map.toList updatedComponents
        , any isExpired $ entityComponents entityData
        ]

      newWorld = w
        { worldEntityComponents = updatedComponents
        }

      events = map DestroyEntity expiredEntities

  handleWorldEvents (return newWorld) events

  where
    updateLifetime comp =
      case componentData comp of
        LifetimeData remaining ->
          comp
            { componentData =
                LifetimeData (remaining - dt)
            }

        _ -> comp

    isExpired comp =
      case componentData comp of
        LifetimeData remaining -> remaining <= 0
        HealthData health _ -> health <= 0
        _ -> False



limitedTimeComponent :: Entity -> Float -> Component
limitedTimeComponent entity timer = Component
  { componentEntity = entity
  , componentData = LifetimeData timer
  , componentPicture = NoPicture
  , componentUpdate = componentNothingUpdate
  }

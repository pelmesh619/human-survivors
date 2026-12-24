module Update where

import CircleCollider
import ComponentUtils
import Control.Monad (foldM)
import Data.List (find, tails)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Enemies.Enemy (isEnemy)
import Types
import VectorMath
import World

updateAISystem :: Float -> World -> IO World
updateAISystem _ w =
  return $
    w
      { worldEntityComponents =
          Map.mapWithKey updateEntity (worldEntityComponents w)
      }
  where
    targetPosition = playerPosition (worldPlayer w)

    updateEntity _ entityData =
      let components = entityComponents entityData
       in case (find isAI components, find isTransform components) of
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
               in entityData {entityComponents = updateTransformVelocity newVelocity components}
            _ -> entityData

    isAI
      Component
        { componentData = AIData _ _
        } = True
    isAI _ = False

    isTransform
      Component
        { componentData = TransformData _ _
        } = True
    isTransform _ = False

    updateTransformVelocity velocity components =
      case break isTransform components of
        (before, comp : after) ->
          before
            ++ [ comp
                   { componentData =
                       case componentData comp of
                         TransformData position _ ->
                           TransformData position velocity
                         other -> other
                   }
               ]
            ++ after
        _ -> components

    normalizeSafe (Vector2 x y) =
      let len = sqrt (x * x + y * y)
       in if len < 0.0001
            then Vector2 0 0
            else Vector2 (x / len) (y / len)

handleWorldEvents :: IO World -> [WorldEvent] -> IO World
handleWorldEvents w [] = w
handleWorldEvents w (event : events) = handleWorldEvents (w >>= (handleWorldEvent event)) events

updateCollisionSystem :: Float -> World -> IO World
updateCollisionSystem _ world = do
  let colliders = mapMaybe getCollider (Map.elems $ worldEntityComponents world)
      currentContacts =
        Map.fromList
          [ (ContactPair entityA entityB, triggerA || triggerB)
          | (colliderA' : rest) <- tails colliders,
            colliderB' <- rest,
            let (entityA, positionA, colliderA, triggerA) = colliderA',
            let (entityB, positionB, colliderB, triggerB) = colliderB',
            checkCollision colliderA positionA colliderB positionB
          ]
      events = contactTransitions (worldActiveContacts world) currentContacts
      world' = world {worldActiveContacts = currentContacts}
  foldM handleContactEvent world' events
  where
    getCollider entityData = do
      colliderComponent <- find isCollider (entityComponents entityData)
      transformComponent <- find isTransform (entityComponents entityData)
      case (componentData colliderComponent, componentData transformComponent) of
        (ColliderData collider trigger, TransformData position _) ->
          Just
            ( entityEntity entityData,
              position,
              collider,
              trigger
            )
        _ -> Nothing

    isCollider Component {componentData = ColliderData _ _} = True
    isCollider _ = False

    isTransform
      Component
        { componentData = TransformData _ _
        } = True
    isTransform _ = False

contactTransitions ::
  Map ContactPair Bool ->
  Map ContactPair Bool ->
  [ContactEvent]
contactTransitions previous current =
  [ ContactEvent pair phase trigger
  | (pair, trigger) <- Map.toList current,
    let phase = if Map.member pair previous then ContactStay else ContactEnter
  ]
    ++ [ ContactEvent pair ContactExit trigger
       | (pair, trigger) <- Map.toList previous,
         not (Map.member pair current)
       ]

handleContactEvent :: World -> ContactEvent -> IO World
handleContactEvent world event
  | contactPhase event /= ContactEnter = return world
  | otherwise =
      let ContactPair entityA entityB = contactPair event
       in case (isProjectile world entityA, isProjectile world entityB) of
            (True, _)
              | contactIsTrigger event && isEnemyEntity world entityB ->
                  damageEnemyWithProjectile world entityA entityB
            (_, True)
              | contactIsTrigger event && isEnemyEntity world entityA ->
                  damageEnemyWithProjectile world entityB entityA
            _
              | entityA == playerEntityId (worldPlayer world) && isEnemyEntity world entityB ->
                  handleWorldEvent (PlayerHit entityB) world
              | entityB == playerEntityId (worldPlayer world) && isEnemyEntity world entityA ->
                  handleWorldEvent (PlayerHit entityA) world
              | otherwise -> return world

isProjectile :: World -> Entity -> Bool
isProjectile world entity =
  case findComponentDataByEntity world entity (ProjectileData 0) of
    Just (ProjectileData _) -> True
    _ -> False

isEnemyEntity :: World -> Entity -> Bool
isEnemyEntity world entity =
  maybe False isEnemy (findEntityDataByEntity world entity)

damageEnemyWithProjectile :: World -> Entity -> Entity -> IO World
damageEnemyWithProjectile world projectile enemy =
  case ( findComponentDataByEntity world projectile (ProjectileData 0),
         findComponentDataByEntity world enemy HealthData
       ) of
    (Just (ProjectileData damage), Just (HealthData health totalHealth)) -> do
      let newHealth = max 0 (health - max 0 damage)
          damagedWorld =
            changeComponentDataByEntity
              world
              enemy
              HealthData
              (const $ HealthData newHealth totalHealth)
          scoredWorld =
            if health > 0 && newHealth <= 0
              then damagedWorld {worldScore = worldScore damagedWorld + 1}
              else damagedWorld
      return $ removeEntity scoredWorld projectile
    _ -> return world

updateLifetimeSystem :: Float -> World -> IO World
updateLifetimeSystem dt w = do
  let updatedComponents =
        Map.map (\ed -> ed {entityComponents = map updateLifetime $ entityComponents ed}) (worldEntityComponents w)

      expiredEntities =
        [ entity
        | (entity, entityData) <- Map.toList updatedComponents,
          any isExpired $ entityComponents entityData
        ]

      newWorld =
        w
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
limitedTimeComponent entity timer =
  Component
    { componentEntity = entity,
      componentData = LifetimeData timer,
      componentPicture = NoPicture,
      componentUpdate = componentNothingUpdate
    }

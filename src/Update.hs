module Update where

import CircleCollider
import ComponentUtils
import Constants
import Control.Monad (foldM)
import Data.List (find, foldl', tails)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Enemies.Enemy (isEnemy)
import Types
import Types (HealthOnDeathAction (OnDeathDestroy))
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
      resolvedWorld =
        foldl'
          resolveSolidContact
          world
          [ (pair, isTrigger)
          | (pair, isTrigger) <- Map.toList currentContacts
          ]
      events = contactTransitions (worldActiveContacts world) currentContacts
      world' = resolvedWorld {worldActiveContacts = currentContacts}
  foldM handleContactEvent world' events
  where
    getCollider entityData = do
      colliderComponent <- find hasColliderData (entityComponents entityData)
      transformComponent <- find hasTransformData (entityComponents entityData)
      case (componentData colliderComponent, componentData transformComponent) of
        (ColliderData collider trigger, TransformData position _) ->
          Just
            ( entityEntity entityData,
              entityPosition world (entityEntity entityData) position,
              collider,
              trigger
            )
        _ -> Nothing

resolveSolidContact :: World -> (ContactPair, Bool) -> World
resolveSolidContact world (_, True) = world
resolveSolidContact world (ContactPair entityA entityB, False) =
  case (getCollisionBody world entityA, getCollisionBody world entityB) of
    (Just (positionA, colliderA, unstoppableA), Just (positionB, colliderB, unstoppableB))
      | Just (normal, penetration) <- collisionSeparation colliderA positionA colliderB positionB,
        penetration > 0 ->
          let (shareA, shareB) =
                if unstoppableA && unstoppableB
                  then (0, 0)
                  else
                    if unstoppableA
                      then (0, 1)
                      else
                        if unstoppableB
                          then (1, 0)
                          else (0.5, 0.5)
              positionA' = positionA `subVec` (normal `mulVec` (penetration * shareA))
              positionB' = positionB `addVec` (normal `mulVec` (penetration * shareB))
              movedA = setEntityPosition world entityA positionA'
           in setEntityPosition movedA entityB positionB'
    _ -> world

getCollisionBody :: World -> Entity -> Maybe (Position, ColliderInfo, Bool)
getCollisionBody world entity = do
  entityData <- findEntityDataByEntity world entity
  colliderComponent <- find isCollider (entityComponents entityData)
  transformComponent <- find isTransform (entityComponents entityData)
  case (componentData colliderComponent, componentData transformComponent) of
    (ColliderData collider _, TransformData position _) ->
      Just
        ( entityPosition world entity position,
          collider,
          any isUnstoppable (entityComponents entityData)
        )
    _ -> Nothing
  where
    isCollider Component {componentData = ColliderData _ _} = True
    isCollider _ = False
    isTransform Component {componentData = TransformData _ _} = True
    isTransform _ = False
    isUnstoppable Component {componentData = UnstoppableData} = True
    isUnstoppable _ = False

hasColliderData :: Component -> Bool
hasColliderData Component {componentData = ColliderData _ _} = True
hasColliderData _ = False

hasTransformData :: Component -> Bool
hasTransformData Component {componentData = TransformData _ _} = True
hasTransformData _ = False

entityPosition :: World -> Entity -> Position -> Position
entityPosition world entity fallback
  | entity == playerEntityId (worldPlayer world) = playerPosition (worldPlayer world)
  | otherwise = fallback

setEntityPosition :: World -> Entity -> Position -> World
setEntityPosition world entity position =
  let updatedWorld =
        changeComponentDataByEntity world entity TransformData $ \componentData' ->
          case componentData' of
            TransformData _ velocity -> TransformData position velocity
            other -> other
   in if entity == playerEntityId (worldPlayer world)
        then
          updatedWorld
            { worldPlayer = (worldPlayer updatedWorld) {playerPosition = position}
            }
        else updatedWorld

collisionSeparation ::
  ColliderInfo ->
  Position ->
  ColliderInfo ->
  Position ->
  Maybe (Vector2 Float, Float)
collisionSeparation colliderA positionA colliderB positionB =
  case (colliderA, colliderB) of
    (CircleCollider radiusA offsetA, CircleCollider radiusB offsetB) ->
      let centerA = positionA `addVec` offsetA
          centerB = positionB `addVec` offsetB
          delta = centerB `subVec` centerA
          distanceBetween = lenVec delta
          penetration = radiusA + radiusB - distanceBetween
          normal = if distanceBetween < 0.0001 then Vector2 1 0 else delta `divVec` distanceBetween
       in if penetration > 0 then Just (normal, penetration) else Nothing
    (CircleCollider radius offset, RectangleCollider width height rectOffset) ->
      circleRectangleSeparation
        (positionA `addVec` offset)
        radius
        (positionB `addVec` rectOffset)
        width
        height
    (RectangleCollider width height rectOffset, CircleCollider radius offset) -> do
      (normal, penetration) <-
        circleRectangleSeparation
          (positionB `addVec` offset)
          radius
          (positionA `addVec` rectOffset)
          width
          height
      return (negVec normal, penetration)
    (RectangleCollider widthA heightA offsetA, RectangleCollider widthB heightB offsetB) ->
      let Vector2 ax ay = positionA `addVec` offsetA
          Vector2 bx by = positionB `addVec` offsetB
          dx = bx - ax
          dy = by - ay
          overlapX = (widthA + widthB) / 2 - abs dx
          overlapY = (heightA + heightB) / 2 - abs dy
       in if overlapX <= 0 || overlapY <= 0
            then Nothing
            else
              if overlapX < overlapY
                then Just (Vector2 (if dx < 0 then -1 else 1) 0, overlapX)
                else Just (Vector2 0 (if dy < 0 then -1 else 1), overlapY)

circleRectangleSeparation ::
  Position ->
  Float ->
  Position ->
  Float ->
  Float ->
  Maybe (Vector2 Float, Float)
circleRectangleSeparation (Vector2 cx cy) radius (Vector2 rx ry) width height =
  let halfWidth = width / 2
      halfHeight = height / 2
      closestX = max (rx - halfWidth) (min cx (rx + halfWidth))
      closestY = max (ry - halfHeight) (min cy (ry + halfHeight))
      delta = Vector2 (closestX - cx) (closestY - cy)
      distanceBetween = lenVec delta
   in if distanceBetween > 0.0001
        then
          let penetration = radius - distanceBetween
           in if penetration > 0
                then Just (delta `divVec` distanceBetween, penetration)
                else Nothing
        else
          let distances =
                [ (cx - (rx - halfWidth), Vector2 (-1) 0),
                  ((rx + halfWidth) - cx, Vector2 1 0),
                  (cy - (ry - halfHeight), Vector2 0 (-1)),
                  ((ry + halfHeight) - cy, Vector2 0 1)
                ]
              (edgeDistance, outward) = minimumByDistance distances
           in Just (negVec outward, radius + edgeDistance)
  where
    minimumByDistance (first : rest) = foldl' choose first rest
    minimumByDistance [] = (0, Vector2 1 0)
    choose a@(distanceA, _) b@(distanceB, _)
      | distanceB < distanceA = b
      | otherwise = a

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
              | hasWallTag (findEntityDataByEntity world entityB) ->
                  return $ removeEntity world entityA
              | contactIsTrigger event && isEnemyEntity world entityB ->
                  damageEnemyWithProjectile world entityA entityB
            (_, True)
              | hasWallTag (findEntityDataByEntity world entityA) ->
                  return $ removeEntity world entityB
              | contactIsTrigger event && isEnemyEntity world entityA ->
                  damageEnemyWithProjectile world entityB entityA
            _
              | entityA == playerEntityId (worldPlayer world) && isEnemyEntity world entityB ->
                  handleWorldEvent (PlayerHit entityB) world
              | entityB == playerEntityId (worldPlayer world) && isEnemyEntity world entityA ->
                  handleWorldEvent (PlayerHit entityA) world
              | otherwise -> return world
  where
    hasWallTag :: Maybe EntityData -> Bool
    hasWallTag (Just ed) = elem wallTag (entityTags ed)
    hasWallTag Nothing = False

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
    (Just (ProjectileData damage), Just (HealthData health totalHealth onDeathAction)) -> do
      let newHealth = max 0 (health - max 0 damage)
          damagedWorld =
            changeComponentDataByEntity
              world
              enemy
              HealthData
              (const $ HealthData newHealth totalHealth onDeathAction)
          scoredWorld =
            if health > 0 && newHealth <= 0
              then
                let stats = worldRunStats damagedWorld
                 in damagedWorld
                      { worldScore = worldScore damagedWorld + 1,
                        worldRunStats =
                          stats {runEnemiesKilled = runEnemiesKilled stats + 1}
                      }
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
          entity /= playerEntityId (worldPlayer w),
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
        HealthData health _ onDeathAction -> health <= 0 && onDeathAction == OnDeathDestroy
        _ -> False

limitedTimeComponent :: Entity -> Float -> Component
limitedTimeComponent entity timer =
  Component
    { componentEntity = entity,
      componentData = LifetimeData timer,
      componentPicture = NoPicture,
      componentUpdate = componentNothingUpdate
    }

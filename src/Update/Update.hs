module Update.Update where

import ComponentUtils
import qualified Data.Map.Strict as Map
import Types
import World

handleWorldEvents :: IO World -> [WorldEvent] -> IO World
handleWorldEvents w [] = w
handleWorldEvents w (event : events) = handleWorldEvents (w >>= (handleWorldEvent event)) events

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

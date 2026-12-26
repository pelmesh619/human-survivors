module Update.AI where

import Data.Foldable (find)
import qualified Data.Map.Strict as Map
import Types
import VectorMath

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
                  TransformData position _ = componentData transformComp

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

module Player where

import Graphics.Gloss

import Types
import World
import VectorMath
import Render
import ComponentUtils
import CircleCollider
import Types (HealthOnDeathAction(OnDeathNothing))

playerTransformComponent :: Entity -> Position -> Velocity -> Component
playerTransformComponent entity pos vel = Component
  { componentEntity = entity
  , componentData = TransformData pos vel
  , componentPicture = NoPicture
  , componentUpdate = \dt comp w -> (comp { componentData = TransformData (playerPosition $ worldPlayer w) vel }, [])
  }

playerRenderComponent :: Entity -> String -> Component
playerRenderComponent entity spriteName = Component
  { componentEntity = entity
  , componentData = RenderData "Player" 5 False
  , componentPicture = DynamicPicture (
    \w _ ->
      let Just (TransformData pos _) = findTransformDataByEntity w entity
      in case getSprite w spriteName of
          Just pic -> translateByVector pos $ scale (fromIntegral $ playerDirection $ worldPlayer w) 1 $ pic
          Nothing  -> mempty
    )
  , componentUpdate = componentNothingUpdate
  }

movePlayer :: Vector2 Float -> Player -> Player
movePlayer dv@(Vector2 x _) player = player 
  { playerPosition = playerPosition player `addVec` dv
  , playerDirection = if x > 0 then 1 else if x < 0 then -1 else playerDirection player
  }

playerEntityData :: Entity -> EntityData
playerEntityData entity = EntityData
  { entityEntity = entity
  , entityTags = ["Player"]
  , entityComponents =
    [ playerTransformComponent entity (Vector2 0 0) (Vector2 0 0)
    , circleColliderComponent entity (CircleCollider 12 zeroVector)
    , playerRenderComponent entity "vampire"
    , Component entity (HealthData 40 100 OnDeathNothing) NoPicture componentNothingUpdate
    ]
  }


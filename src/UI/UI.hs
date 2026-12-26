module UI.UI where

import ComponentUtils
import Graphics.Gloss
import Render
import StringUtils
import Types
import UI.Cooldown
import UI.HealthBar
import VectorMath

uiEntityData :: Entity -> Entity -> EntityData
uiEntityData entity playerEntity =
  EntityData
    { entityEntity = entity,
      entityTags = ["UI"],
      entityComponents =
        [ cooldownUIComponent
            entity
            playerEntity
            "Blood Explosion"
            "Q"
            (Vector2 (-100) (-280)),
          healthBarUIComponent entity playerEntity,
          Component
            entity
            (RenderData "UI" 100 True)
            ( DynamicPictureIO
                ( \w _ -> do
                    displayText <- rightAlignedTextIO 0.2 ("Score: " ++ show (worldScore w))
                    return $ translateByVector (screenTopRightCorner w `addVec` (Vector2 (-30) (-40))) $ color white $ displayText
                )
            )
            componentNothingUpdate,
          displayDebugRenderComponent entity
        ]
    }

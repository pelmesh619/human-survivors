module UI.HealthBar where

import Data.List (find)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map

import Graphics.Gloss

import Types
import Camera
import ComponentUtils
import StringUtils
import Render
import VectorMath
import World


healthBarUIComponent :: Entity -> Entity -> Component
healthBarUIComponent uiEntity owner =
  Component
    { componentEntity = uiEntity
    , componentData = RenderData "UI" 100 True
    , componentPicture = DynamicPictureIO $ \world _ ->
      case findComponentDataByEntity world owner HealthData of
        Just (HealthData hp totalHp _) -> drawHealthBar world hp totalHp
        _ -> drawHealthBar world 0 0
    , componentUpdate = componentNothingUpdate
    }

drawHealthBar :: World -> Float -> Float -> IO Picture
drawHealthBar world hp totalHp = do
  let captionText = if totalHp == 0 then "No data" else (zeroFillInt 3 (round hp)) ++ " / " ++ show (round totalHp)

  captionTextWidth <- getTextWidth captionText
  captionTextHeight <- getTextHeight captionText

  let textScale = 50 / captionTextHeight
      filledPixels = (if totalHp == 0 then 0 else hp / totalHp * 290)
      background = color (makeColor 1 1 1 0.5) $ rectangleSolid 300 50
      healthPart = translate (-(290 - filledPixels) / 2) 0 $ color (makeColor 0.1 0.9 0.1 0.9) $ rectangleSolid filledPixels 40
  caption <- centeredTextIO textScale captionText

  return $ translateByVector (screenTopLeftCorner world `addVec` (Vector2 30 (-40 * getInterfaceScale world))) 
         $ interfaceScale world $ translate 150 0
         $ Pictures [background, healthPart, caption]

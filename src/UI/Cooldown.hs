module UI.Cooldown where

import Camera
import ComponentUtils
import Data.List (find)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Graphics.Gloss
import ScriptHelpers
import StringUtils
import Types

cooldownUIComponent ::
  Entity ->
  Entity ->
  String ->
  String ->
  Position ->
  Component
cooldownUIComponent uiEntity owner abilityName hotkey position =
  Component
    { componentEntity = uiEntity,
      componentData = RenderData "UI" 100 True,
      componentPicture = DynamicPicture $ \world _ ->
        let cooldown =
              findCooldown owner abilityName world

            picture =
              case cooldown of
                Nothing -> mempty
                Just (remaining, duration) ->
                  drawCooldown
                    position
                    hotkey
                    duration
                    remaining
         in interfaceScale world picture,
      componentUpdate = componentNothingUpdate
    }

findCooldown ::
  Entity ->
  String ->
  World ->
  Maybe (Float, Float)
findCooldown owner abilityName world = do
  ed <- Map.lookup owner (worldEntityComponents world)

  comp <-
    find
      ( \c ->
          case componentData c of
            ScriptData name _ _ ->
              componentEntity c == owner && abilityName == name
            _ -> False
      )
      (entityComponents ed)

  case componentData comp of
    ScriptData name scriptVars _ ->
      if name == abilityName then Just (cooldownScriptDataExtractor scriptVars) else Nothing
    _ -> Nothing

drawCooldown ::
  Position ->
  String ->
  Float ->
  Float ->
  Picture
drawCooldown (Vector2 x y) hotkey duration remaining =
  let size = 64

      progress =
        if duration <= 0
          then 1
          else max 0 (min 1 (1 - remaining / duration))

      isReady = remaining <= 0

      background =
        translate x y $
          color (makeColor 0.1 0.1 0.1 0.9) $
            rectangleSolid size size

      icon =
        translate x y $
          color (makeColor 0.7 0.05 0.1 1) $
            circleSolid 22

      cooldownOverlay =
        translate x y $
          color (makeColor 0 0 0 0.65) $
            rectangleSolid size (size * (1 - progress))

      timer =
        if isReady
          then
            translate (x - 20) (y - 5) $
              scale 0.12 0.12 $
                color white $
                  text "READY"
          else
            translate (x - 10) (y - 5) $
              scale 0.15 0.15 $
                color white $
                  text (roundToStr 1 remaining)

      keyLabel =
        translate (x - 8) (y - 43) $
          scale 0.12 0.12 $
            color white $
              text hotkey
   in Pictures
        [ background,
          icon,
          if isReady then mempty else cooldownOverlay,
          timer,
          keyLabel
        ]

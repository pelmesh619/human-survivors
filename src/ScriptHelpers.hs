module ScriptHelpers where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map

import Types

cooldownScriptDataConstructor :: Float -> Float -> Map String ComponentScriptDataType
cooldownScriptDataConstructor timer duration =
  Map.fromList [("cooldownTimer", ComponentScriptDataFloat timer), ("cooldownDuration", ComponentScriptDataFloat duration)]

cooldownScriptDataExtractor :: Map String ComponentScriptDataType -> (Float, Float)
cooldownScriptDataExtractor scriptVariables =
  let (ComponentScriptDataFloat remaining) = Map.findWithDefault (ComponentScriptDataFloat 999) "cooldownTimer" scriptVariables
      (ComponentScriptDataFloat duration) = Map.findWithDefault (ComponentScriptDataFloat 999) "cooldownDuration" scriptVariables
   in (remaining, duration)

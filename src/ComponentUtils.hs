{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module ComponentUtils where

import Constants
import Data.Data (toConstr)
import Types

class DummyConstruct a r where
  dummy :: a -> r

instance DummyConstruct ComponentData ComponentData where
  dummy x = x

instance (DummyConstruct b r) => DummyConstruct (a -> b) r where
  dummy f = dummy (f undefined)

isComponentDataMadeWith :: (DummyConstruct c ComponentData) => c -> ComponentData -> Bool
isComponentDataMadeWith ctor val = toConstr val == toConstr (dummy ctor :: ComponentData)

hasComponentData :: (DummyConstruct c ComponentData) => c -> Component -> Bool
hasComponentData ctor comp = isComponentDataMadeWith ctor (componentData comp)

replaceComponent :: Component -> Component -> [Component] -> [Component]
replaceComponent old new components =
  case break (== old) components of
    (before, _ : after) -> before ++ new : after
    _ -> components

componentNothingUpdate :: Float -> Component -> World -> (Component, [WorldEvent])
componentNothingUpdate _ comp _ = (comp, [])

hasWallTag :: Maybe EntityData -> Bool
hasWallTag (Just ed) = elem wallTag (entityTags ed)
hasWallTag Nothing = False

hasColliderData :: Component -> Bool
hasColliderData Component {componentData = ColliderData _ _} = True
hasColliderData _ = False

hasTransformData :: Component -> Bool
hasTransformData Component {componentData = TransformData _ _} = True
hasTransformData _ = False

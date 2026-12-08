{-# LANGUAGE FlexibleContexts #-}

module World where

import Types
import ComponentUtils

handleWorldEvent :: WorldEvent -> World -> World
handleWorldEvent (CustomAction func) world = func world
handleWorldEvent (DestroyEntity entity) world = world
  { worldEntities = filter (\x -> x /= entity) (worldEntities world)
  , worldComponents = filter (\x -> (componentEntity x) /= entity) (worldComponents world)
  }

findTransformByEntity :: World -> Entity -> Maybe Component
findTransformByEntity world entity = helper (worldComponents world)
  where
    helper [] = Nothing
    helper (c:cs) = if (componentEntity c == entity) then helper2 c (componentData c) cs else helper cs
    helper2 c (TransformData _ _) _ = Just c
    helper2 _ _ cs = helper cs

removeTransformByEntity :: World -> Entity -> World
removeTransformByEntity world entity = helper (worldComponents world) []
  where
    helper [] _ = world
    helper (c:cs) acc = if (componentEntity c == entity) then world { worldComponents = acc ++ cs } else helper cs (c : acc)

findComponentByEntity :: (DummyConstruct c ComponentData) => World -> Entity -> c -> Maybe Component
findComponentByEntity world entity dataConstructor = helper (worldComponents world)
  where
    helper [] = Nothing
    helper (c:cs) = if componentEntity c == entity && hasComponentData c dataConstructor then Just c else helper cs

findComponentDataByEntity :: (DummyConstruct c ComponentData) => World -> Entity -> c -> Maybe ComponentData
findComponentDataByEntity w e ctor = fmap componentData $ findComponentByEntity w e ctor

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

removeComponentByFilter :: World -> (Component -> Bool) -> World
removeComponentByFilter world predicate = world { worldComponents = filter (not . predicate) (worldComponents world) }

removeComponentByEntity :: World -> Entity -> World
removeComponentByEntity world entity = removeComponentByFilter world (\comp -> componentEntity comp == entity)

findComponentByEntity :: (DummyConstruct c ComponentData) => World -> Entity -> c -> Maybe Component
findComponentByEntity world entity dataConstructor = helper (worldComponents world)
  where
    helper [] = Nothing
    helper (c:cs) = if componentEntity c == entity && hasComponentData c dataConstructor then Just c else helper cs

findComponentDataByEntity :: (DummyConstruct c ComponentData) => World -> Entity -> c -> Maybe ComponentData
findComponentDataByEntity w e ctor = fmap componentData $ findComponentByEntity w e ctor

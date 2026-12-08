{-# LANGUAGE FlexibleContexts #-}

module World where

import Data.List (find)

import Types
import ComponentUtils

handleWorldEvent :: WorldEvent -> World -> World
handleWorldEvent (CustomAction func) world = func world
handleWorldEvent (DestroyEntity entity) world = world
  { worldEntities = filter (\x -> x /= entity) (worldEntities world)
  , worldComponents = filter (\x -> (componentEntity x) /= entity) (worldComponents world)
  }

findTransformByEntity :: World -> Entity -> Maybe Component
findTransformByEntity world entity = findComponentByEntity world entity TransformData

findComponentsByFilter :: World -> (Component -> Bool) -> [Component]
findComponentsByFilter world predicate = filter predicate (worldComponents world)

findComponentsByEntity :: World -> Entity -> [Component]
findComponentsByEntity world entity = findComponentsByFilter world (\comp -> componentEntity comp == entity)

removeComponentByFilter :: World -> (Component -> Bool) -> World
removeComponentByFilter world predicate = world { worldComponents = filter (not . predicate) (worldComponents world) }

removeComponentByEntity :: World -> Entity -> World
removeComponentByEntity world entity = removeComponentByFilter world (\comp -> componentEntity comp == entity)

findComponentByEntity :: (DummyConstruct c ComponentData) => World -> Entity -> c -> Maybe Component
findComponentByEntity world entity dataConstructor = find (hasComponentData dataConstructor) $ findComponentsByEntity world entity

findComponentDataByEntity :: (DummyConstruct c ComponentData) => World -> Entity -> c -> Maybe ComponentData
findComponentDataByEntity w e ctor = fmap componentData $ findComponentByEntity w e ctor

changeComponentByEntity :: (DummyConstruct c ComponentData) => World -> Entity -> c -> (Component -> Component) -> World
changeComponentByEntity w e ctor newComp = case findComponentByEntity w e ctor of
  (Just oldComponent) -> w { worldComponents = map (\comp -> if comp /= oldComponent then comp else newComp comp) $ worldComponents w }
  Nothing -> w

changeComponentDataByEntity :: (DummyConstruct c ComponentData) => World -> Entity -> c -> (ComponentData -> ComponentData) -> World
changeComponentDataByEntity w e ctor newCompData =
  changeComponentByEntity w e ctor (\comp -> comp { componentData = newCompData $ componentData comp })

{-# LANGUAGE FlexibleContexts #-}

module World where

import Data.IORef
import Data.List (find)
import Data.Containers.ListUtils (nubOrd)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map

import Types
import ComponentUtils

handleWorldEvent :: WorldEvent -> World -> IO World
handleWorldEvent (CustomAction func) world = return $ func world
handleWorldEvent (CustomActionIO func) world = func world
handleWorldEvent (DestroyEntity entity) world = return $ world
  { worldEntities = filter (\x -> x /= entity) (worldEntities world)
  -- , worldComponents = filter (\x -> (componentEntity x) /= entity) (worldComponents world)
  , worldEntityComponents = Map.delete entity (worldEntityComponents world)
  }
handleWorldEvent EmptyEvent world = return $ world

findTransformByEntity :: World -> Entity -> Maybe Component
findTransformByEntity world entity = findComponentByEntity world entity TransformData

findTransformDataByEntity :: World -> Entity -> Maybe ComponentData
findTransformDataByEntity world entity = (fmap componentData) $ findTransformByEntity world entity

-- findComponentsByFilter :: World -> (Component -> Bool) -> [Component]
-- findComponentsByFilter world predicate = filter predicate (worldComponents world)

findComponentsByComponentData :: (DummyConstruct c ComponentData) => World -> c -> [Component]
findComponentsByComponentData world dataConstructor = filter (hasComponentData dataConstructor) (worldComponents_ world)

findComponentsByEntity :: World -> Entity -> [Component]
findComponentsByEntity world entity = helper (Map.lookup entity $ worldEntityComponents world)
  where
    helper Nothing = []
    helper (Just components) = components

-- removeComponentByFilter :: World -> (Component -> Bool) -> World
-- removeComponentByFilter world predicate = world
--   { worldComponents = filter (not . predicate) (worldComponents world)
--   , worldEntityComponents = Map.map (filter (not . predicate)) $ worldEntityComponents world
--   }

removeComponentByEntity :: World -> Entity -> World
removeComponentByEntity world entity = 
  world { worldEntityComponents = Map.delete entity (worldEntityComponents world) }

findComponentByEntity :: (DummyConstruct c ComponentData) => World -> Entity -> c -> Maybe Component
findComponentByEntity world entity dataConstructor = find (hasComponentData dataConstructor) $ findComponentsByEntity world entity

findComponentDataByEntity :: (DummyConstruct c ComponentData) => World -> Entity -> c -> Maybe ComponentData
findComponentDataByEntity w e ctor = fmap componentData $ findComponentByEntity w e ctor

changeComponentByEntity :: (DummyConstruct c ComponentData) => World -> Entity -> c -> (Component -> Component) -> World
changeComponentByEntity w e ctor newComp = case findComponentByEntity w e ctor of
  (Just oldComponent) -> w
    { 
    -- worldComponents = map (\comp -> if comp /= oldComponent then comp else newComp comp) $ worldComponents w
    -- , 
    worldEntityComponents = Map.adjust (map (\comp -> if comp /= oldComponent then comp else newComp comp)) e $ worldEntityComponents w
    }
  Nothing -> w

changeComponentDataByEntity :: (DummyConstruct c ComponentData) => World -> Entity -> c -> (ComponentData -> ComponentData) -> World
changeComponentDataByEntity w e ctor newCompData =
  changeComponentByEntity w e ctor (\comp -> comp { componentData = newCompData $ componentData comp })

countComponentsByEntity :: World -> Entity -> Int
countComponentsByEntity w e = helper (Map.lookup e $ worldEntityComponents w)
  where
    helper Nothing = 0
    helper (Just components) = length components

addItem :: Ord k => k -> v -> Map k [v] -> Map k [v]
addItem k v = Map.insertWith (++) k [v]

addComponents :: World -> [Component] -> World
-- addComponents w [] = w { worldEntities = nubOrd (map componentEntity $ worldComponents_ w) }
addComponents w comps = (w
  { -- worldComponents = comps ++ worldComponents w
  -- , 
  worldEntityCounter = foldr (max) (worldEntityCounter w) $ map (fromIntegral . entityId . componentEntity) comps
  , worldEntityComponents = Map.unionWith (++) (worldEntityComponents w) $ Map.fromListWith (++) [(componentEntity comp, [comp]) | comp <- comps]
  })
  -- { worldEntities = nubOrd (map componentEntity $ worldComponents_ w) }
-- addComponents w (c:cs) = addComponents (w
--   { worldComponents = c : worldComponents w
--   , worldEntityCounter = max (worldEntityCounter w) (fromIntegral $ entityId $ componentEntity c)
--   , worldEntityComponents = addItem (componentEntity c) c $ worldEntityComponents w
--   }) cs

worldComponents_ :: World -> [Component]
worldComponents_ w = mconcat $ Map.elems (worldEntityComponents w)

-- reloadComponentsMap :: World -> World
-- reloadComponentsMap w = w {
--   worldEntityComponents = Map.fromListWith (++) [(componentEntity comp, [comp]) | comp <- worldComponents w]
-- }

addComponent :: World -> Component -> World
addComponent w comp = addComponents w [comp]

loadScene :: World -> Scene -> World
loadScene w scene = addComponents w (sceneComponents scene)

initWorld
  :: Player
  -> [Component]
  -> Entity
  -> (Int, Int)
  -> IORef Double
  -> IORef Int
  -> IORef Double
  -> World
initWorld player components cameraEntity resolution targetDt lockFpsRef lockFpsRef2 = addComponents
  World
    { player = player
    , worldEntities = []
    , worldComponents = []
    , worldEntityComponents = Map.empty
    , worldScore = 0
    , worldInputState = InputState [] (0, 0)
    , activeCamera = cameraEntity
    , timePassed = 0
    , worldEntityCounter = 0
    , screenResolution = resolution
    , targetDt = targetDt
    , lastUpdate = 0
    , fpsFrames = 0
    , fpsLastTime = 0
    , fpsDisplay = "0"
    , accumulator = 0
    , targetFps = 0
    , lockFpsRef = lockFpsRef
    , lockFpsRef2 = lockFpsRef2
    , debugMenu = False
    }
  components
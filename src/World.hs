{-# LANGUAGE FlexibleContexts #-}

module World where

import ComponentUtils
import Data.Containers.ListUtils (nubOrd)
import Data.IORef
import Data.List (find, sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Graphics.Gloss
import SpritePool
import Types
import VectorMath

handleWorldEvent :: WorldEvent -> World -> IO World
handleWorldEvent (CustomAction func) world = return $ func world
handleWorldEvent (CustomActionIO func) world = func world
handleWorldEvent (DestroyEntity entity) world = return $ removeEntity world entity
handleWorldEvent (PlayerHit _) world =
  let playerEntity = playerEntityId $ worldPlayer world
   in case findComponentDataByEntity world playerEntity HealthData of
        Just (HealthData current total onDeathAction)
          | current > 0 ->
              let appliedDamage = min 1 current
                  damagedWorld =
                    changeComponentDataByEntity
                      world
                      playerEntity
                      HealthData
                      (const $ HealthData (max 0 (current - 1)) total onDeathAction)
                  stats = worldRunStats damagedWorld
               in return $
                    damagedWorld
                      { worldRunStats =
                          stats {runDamageTaken = runDamageTaken stats + appliedDamage}
                      }
        _ -> return world
handleWorldEvent EmptyEvent world = return $ world

findTransformByEntity :: World -> Entity -> Maybe Component
findTransformByEntity world entity = findComponentByEntity world entity TransformData

findTransformDataByEntity :: World -> Entity -> Maybe ComponentData
findTransformDataByEntity world entity = (fmap componentData) $ findTransformByEntity world entity

findComponentsByComponentData :: (DummyConstruct c ComponentData) => World -> c -> [Component]
findComponentsByComponentData world dataConstructor = filter (hasComponentData dataConstructor) (worldComponents_ world)

findEntityDataByEntity :: World -> Entity -> Maybe EntityData
findEntityDataByEntity world entity = Map.lookup entity $ worldEntityComponents world

findComponentsByEntity :: World -> Entity -> [Component]
findComponentsByEntity world entity = helper $ (fmap entityComponents) $ findEntityDataByEntity world entity
  where
    helper Nothing = []
    helper (Just components) = components

findEntitiesByTag :: World -> String -> [EntityData]
findEntitiesByTag world tag = mapMaybe (\x -> if elem tag (entityTags x) then Just x else Nothing) $ Map.elems $ worldEntityComponents world

removeEntity :: World -> Entity -> World
removeEntity world entity =
  world {worldEntityComponents = Map.delete entity (worldEntityComponents world)}

findComponentByEntity :: (DummyConstruct c ComponentData) => World -> Entity -> c -> Maybe Component
findComponentByEntity world entity dataConstructor = find (hasComponentData dataConstructor) $ findComponentsByEntity world entity

findComponentDataByEntity :: (DummyConstruct c ComponentData) => World -> Entity -> c -> Maybe ComponentData
findComponentDataByEntity w e ctor = fmap componentData $ findComponentByEntity w e ctor

changeComponentByEntity :: (DummyConstruct c ComponentData) => World -> Entity -> c -> (Component -> Component) -> World
changeComponentByEntity w e ctor newComp = case findComponentByEntity w e ctor of
  (Just oldComponent) ->
    w
      { worldEntityComponents =
          Map.adjust
            ( \ed ->
                ed
                  { entityComponents = map (\comp -> if comp /= oldComponent then comp else newComp comp) $ entityComponents ed
                  }
            )
            e
            $ worldEntityComponents w
      }
  Nothing -> w

changeComponentDataByEntity :: (DummyConstruct c ComponentData) => World -> Entity -> c -> (ComponentData -> ComponentData) -> World
changeComponentDataByEntity w e ctor newCompData =
  changeComponentByEntity w e ctor (\comp -> comp {componentData = newCompData $ componentData comp})

countComponentsByEntity :: World -> Entity -> Int
countComponentsByEntity w e = helper (Map.lookup e $ worldEntityComponents w)
  where
    helper Nothing = 0
    helper (Just entityData) = length $ entityComponents entityData

addItem :: (Ord k) => k -> v -> Map k [v] -> Map k [v]
addItem k v = Map.insertWith (++) k [v]

addEntities :: World -> [EntityData] -> World
addEntities w entities =
  ( w
      { worldEntityCounter = foldr (max) (worldEntityCounter w) $ map (fromIntegral . entityId . entityEntity) entities,
        worldEntityComponents = Map.unionWith mergeEntities (worldEntityComponents w) $ Map.fromListWith mergeEntities [(entityEntity ent, ent) | ent <- entities]
      }
  )
  where
    mergeEntities x y = y {entityComponents = entityComponents x ++ entityComponents y}

worldComponents_ :: World -> [Component]
worldComponents_ w = mconcat $ (map entityComponents) $ Map.elems (worldEntityComponents w)

addEntity :: World -> EntityData -> World
addEntity w entity = addEntities w [entity]

componentToNewEntity :: Component -> EntityData
componentToNewEntity comp = EntityData {entityEntity = componentEntity comp, entityComponents = [comp], entityTags = []}

addComponents :: World -> [Component] -> World
addComponents w comps = addEntities w $ map componentToNewEntity comps

addComponent :: World -> Component -> World
addComponent w comp = addComponents w [comp]

loadScene :: World -> Scene -> World
loadScene w scene =
  let newW =
        w
          { worldPlayer = (worldPlayer w) {playerPosition = zeroVector, playerEntityId = scenePlayerEntity scene},
            worldActiveCamera = sceneMainCameraEntity scene,
            worldEntityComponents = Map.empty,
            worldActiveContacts = Map.empty
          }
   in (scenePostLoading scene) (addEntities newW (sceneEntities scene)) scene

sceneBasedOn :: Scene -> (Scene -> [EntityData]) -> (World -> Scene -> World) -> Scene
sceneBasedOn scene entities postLoading =
  scene {sceneEntities = (sceneEntities scene) ++ (entities scene), scenePostLoading = \w s -> postLoading ((scenePostLoading scene) w s) s}

initWorld ::
  Player ->
  [EntityData] ->
  Entity ->
  (Int, Int) ->
  IORef Int ->
  IORef Double ->
  IORef RenderFPS ->
  World
initWorld player entities cameraEntity resolution lockFpsRef lockFpsRef2 renderFpsRef =
  addEntities
    World
      { worldPlayer = player,
        worldEntityComponents = Map.empty,
        worldScore = 0,
        worldInputState = InputState [] [] [] (0, 0),
        worldActiveCamera = cameraEntity,
        timePassed = 0,
        worldEntityCounter = 0,
        screenResolution = resolution,
        worldPerformanceStats =
          PerformanceStats
            { tpsFrames = 0,
              tpsLastTime = 0,
              tpsDisplay = 0,
              fpsStats = renderFpsRef,
              componentUpdateCalls = 0,
              updateStats = emptyUpdatePerformanceStats
            },
        lockFpsRef = lockFpsRef,
        lockFpsRef2 = lockFpsRef2,
        worldDebugSettings = DebugSettings False False False False,
        worldSpritePool = emptySpritePool,
        gameMode = MainMenu,
        menuSelection = 0,
        worldCurrentActivity = Nothing,
        worldVideoSettings = emptyVideoSettings,
        worldNotConfirmedVideoSettings = emptyVideoSettings,
        worldUiSelections = Map.empty,
        worldExitReason = NoWorldExit,
        worldActiveContacts = Map.empty,
        worldRunStats = RunStats 0 0 0
      }
    entities

initWorldWithComponents ::
  Player ->
  [Component] ->
  Entity ->
  (Int, Int) ->
  IORef Int ->
  IORef Double ->
  IORef RenderFPS ->
  World
initWorldWithComponents player components = initWorld player (map componentToNewEntity components)

getSprite :: World -> String -> Maybe Picture
getSprite w spriteName = Map.lookup spriteName $ sprites $ worldSpritePool w

entityPosition :: World -> Entity -> Position -> Position
entityPosition world entity fallback
  | entity == playerEntityId (worldPlayer world) = playerPosition (worldPlayer world)
  | otherwise = fallback

setEntityPosition :: World -> Entity -> Position -> World
setEntityPosition world entity position =
  let updatedWorld =
        changeComponentDataByEntity world entity TransformData $ \componentData' ->
          case componentData' of
            TransformData _ velocity -> TransformData position velocity
            other -> other
   in if entity == playerEntityId (worldPlayer world)
        then
          updatedWorld
            { worldPlayer = (worldPlayer updatedWorld) {playerPosition = position}
            }
        else updatedWorld

isProjectile :: World -> Entity -> Bool
isProjectile world entity =
  case findComponentDataByEntity world entity (ProjectileData 0) of
    Just (ProjectileData _) -> True
    _ -> False

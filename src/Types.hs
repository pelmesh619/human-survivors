{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveDataTypeable #-}

module Types where

import Data.Data
import Data.IORef
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Graphics.Gloss
import Graphics.Gloss.Interface.IO.Display
import Graphics.Gloss.Interface.IO.Interact
import SpritePool

data Vector2 a = Vector2 a a
  deriving (Eq, Show, Data, Typeable, Ord)

type Position = Vector2 Float

type Velocity = Vector2 Float

type Rotation = Float

data Player = Player
  { playerPosition :: Position,
    score :: Int,
    playerEntityId :: Entity,
    playerDirection :: Int -- 1 for right, -1 for left
  }

data InputState = InputState
  { pressedKeys :: [Key],
    keysToRemove :: [Key],
    keysToRemoveOnNextFrame :: [Key],
    inputStateMouse :: (Float, Float)
  }
  deriving (Eq, Show)

data Entity = Entity
  { entityId :: Int,
    entityName :: String
  }
  deriving (Eq, Show, Ord, Data, Typeable)

data ContactPair = ContactPair Entity Entity
  deriving (Eq, Show, Ord)

data ContactPhase
  = ContactEnter
  | ContactStay
  | ContactExit
  deriving (Eq, Show)

data ContactEvent = ContactEvent
  { contactPair :: ContactPair,
    contactPhase :: ContactPhase,
    contactIsTrigger :: Bool
  }
  deriving (Eq, Show)

data EntityData = EntityData
  { entityEntity :: Entity,
    entityTags :: [String],
    entityComponents :: [Component]
  }
  deriving (Eq, Show)

newtype LayerFilter = LayerFilter {runLayerFilter :: String -> Bool}
  deriving (Typeable)

instance Show LayerFilter where
  show _ = "<LayerFilter>"

instance Eq LayerFilter where
  (==) _ _ = True

layerFilterConstr :: Constr
layerFilterConstr = mkConstr layerFilterDataType "LayerFilter" [] Prefix

layerFilterDataType :: DataType
layerFilterDataType = mkDataType "Types.LayerFilter" [layerFilterConstr]

instance Data LayerFilter where
  gfoldl _ z f = z f
  gunfold _ _ _ = error "gunfold: cannot construct LayerFilter from Data"
  toConstr _ = layerFilterConstr
  dataTypeOf _ = layerFilterDataType

newtype ComponentScript = ComponentScript {runComponentScript :: Float -> Component -> EntityData -> World -> (EntityData, [WorldEvent])}
  deriving (Typeable)

instance Show ComponentScript where
  show _ = "<ComponentScript>"

instance Eq ComponentScript where
  (==) _ _ = True

componentScriptConstr :: Constr
componentScriptConstr = mkConstr componentScriptDataType "ComponentScript" [] Prefix

componentScriptDataType :: DataType
componentScriptDataType = mkDataType "Types.ComponentScript" [componentScriptConstr]

instance Data ComponentScript where
  gfoldl _ z f = z f
  gunfold _ _ _ = error "gunfold: cannot construct ComponentScript from Data"
  toConstr _ = componentScriptConstr
  dataTypeOf _ = componentScriptDataType

data ComponentScriptDataType
  = ComponentScriptDataInt Int
  | ComponentScriptDataString String
  | ComponentScriptDataFloat Float
  | ComponentScriptDataDouble Double
  deriving (Eq, Show, Data, Typeable)

data ColliderInfo
  = CircleCollider
      { circleColliderRadius :: Float,
        circleColliderOffset :: Vector2 Float
      }
  | RectangleCollider
      { rectangleColliderWidth :: Float,
        rectangleColliderHeight :: Float,
        rectangleColliderOffset :: Vector2 Float
      }
  deriving (Eq, Show, Data, Typeable)

data AIBehavior
  = ChasePlayer
  | FleePlayer
  | StandStill
  deriving (Eq, Show, Data, Typeable)

data HealthOnDeathAction = OnDeathDestroy | OnDeathNothing
  deriving (Eq, Show, Data, Typeable)

data ComponentData
  = TransformData Position Velocity
  | HealthData
      { currentHealth :: Float,
        totalHealth :: Float,
        healthOnDeathAction :: HealthOnDeathAction
      }
  | CooldownData
      { cooldownDuration :: Float,
        cooldownRemaining :: Float
      }
  | StoreEntityData Entity
  | RenderData
      { renderLayer :: String,
        renderZ :: Int,
        renderAsInterface :: Bool
      }
  | CameraData
      { cameraLayerFilter :: LayerFilter,
        cameraScale :: Float
      }
  | ColliderData
      { colliderInfo :: ColliderInfo,
        colliderIsTrigger :: Bool
      }
  | UnstoppableData
  | AIData AIBehavior Float
  | LifetimeData Float
  | ScriptData {scriptDataName :: String, scriptVariables :: Map String ComponentScriptDataType, scriptComponentScript :: ComponentScript}
  | ProjectileData Float
  | NoData
  deriving (Eq, Show, Data, Typeable)

data ComponentRenderer
  = StaticPicture Picture
  | DynamicPicture (World -> Float -> Picture)
  | DynamicPictureIO (World -> Float -> IO Picture)
  | NoPicture

data Component = Component
  { componentEntity :: Entity,
    componentData :: ComponentData,
    componentPicture :: ComponentRenderer,
    componentUpdate :: Float -> Component -> World -> (Component, [WorldEvent])
  }

instance Show Component where
  show comp = "Component { componentEntity = " ++ show (componentEntity comp) ++ ", " ++ show (componentData comp) ++ ", ... }"

instance Eq Component where
  (==) comp1 comp2 = componentEntity comp1 == componentEntity comp2 && componentData comp1 == componentData comp2

data RenderFPS = RenderFPS
  { rFrames :: !Int,
    rLastTime :: !Double,
    rCurrent :: !Double
  }

data UpdatePerformanceStats = UpdatePerformanceStats
  { statsUpdateInputTime :: Double,
    statsUpdateAITime :: Double,
    statsUpdateMovementTime :: Double,
    statsUpdateCollisionsTime :: Double,
    statsUpdateLifetimeTime :: Double,
    statsUpdateScriptsTime :: Double,
    statsUpdateComponentsTime :: Double,
    statsHandleEventsTime :: Double
  }
  deriving (Eq, Show)

emptyUpdatePerformanceStats :: UpdatePerformanceStats
emptyUpdatePerformanceStats =
  UpdatePerformanceStats 0 0 0 0 0 0 0 0

data DebugSettings = DebugSettings
  { debugShowMenu :: Bool,
    debugShowPieChart :: Bool,
    debugShowFPS :: Bool,
    debugShowColliders :: Bool
  }

data ScreenMode = WindowedMode | FullScreenMode | BorderlessWindowMode
  deriving (Eq, Show, Enum, Bounded)

data VideoSettings = VideoSettings
  { videoResolution :: (Int, Int),
    videoRefreshRate :: Int,
    videoBitsPerPixel :: Int,
    videoSelectedMonitor :: Int,
    videoScreenMode :: ScreenMode
  }
  deriving (Eq, Show)

emptyVideoSettings :: VideoSettings
emptyVideoSettings = VideoSettings (0, 0) 0 0 0 WindowedMode

defaultVideoSettings :: IO VideoSettings
defaultVideoSettings = do
  monitors <- getMonitors

  if length monitors == 0
    then return emptyVideoSettings
    else do
      displayModes <- getDisplayModes 0
      if length displayModes == 0
        then return emptyVideoSettings
        else do
          let (DisplayMode w h r b) = last displayModes
          return $ VideoSettings (w, h) r b 0 WindowedMode

data PerformanceStats = PerformanceStats
  { tpsFrames :: !Int,
    tpsLastTime :: !Double,
    tpsDisplay :: !Double,
    fpsStats :: IORef RenderFPS,
    componentUpdateCalls :: Int,
    updateStats :: UpdatePerformanceStats
  }

data WorldExitReason = NoWorldExit | ExitGame | RestartWindow
  deriving (Eq, Show)

data RunStats = RunStats
  { runSurvivalSeconds :: Float,
    runEnemiesKilled :: Int,
    runDamageTaken :: Float
  }
  deriving (Eq, Show)

data World = World
  { worldPlayer :: Player,
    worldEntityComponents :: Map Entity EntityData,
    worldScore :: Int,
    worldInputState :: InputState,
    worldActiveCamera :: Entity,
    timePassed :: !Double,
    worldEntityCounter :: Integer,
    screenResolution :: (Int, Int),
    worldPerformanceStats :: PerformanceStats,
    lockFpsRef :: !(IORef Int),
    lockFpsRef2 :: !(IORef Double),
    worldDebugSettings :: DebugSettings,
    worldSpritePool :: SpritePool,
    gameMode :: GameMode,
    menuSelection :: Int,
    worldCurrentActivity :: Maybe ActivityMenu,
    worldVideoSettings :: VideoSettings,
    worldNotConfirmedVideoSettings :: VideoSettings,
    worldUiSelections :: Map String Int,
    worldExitReason :: WorldExitReason,
    worldActiveContacts :: Map ContactPair Bool,
    worldRunStats :: RunStats
  }

debugMenu :: World -> Bool
debugMenu = debugShowMenu . worldDebugSettings

data WorldEvent
  = CustomAction (World -> World)
  | CustomActionIO (World -> IO World)
  | DestroyEntity Entity
  | PlayerHit Entity
  | EmptyEvent

data Scene = Scene
  { sceneEntities :: [EntityData],
    scenePlayerEntity :: Entity,
    sceneMainCameraEntity :: Entity,
    scenePostLoading :: World -> Scene -> World
  }

data GameMode
  = MainMenu
  | Playing
  | Paused
  | MainMenuSettings
  | PauseSettings
  | LootboxMenu
  | CustomMenu
  deriving (Eq, Show)

data ActivityMenu = ActivityMenu
  { activityMenuTitle :: String,
    activityMenuId :: String,
    activityMenuElements :: [ActivityElement]
  }

data ActivityElement
  = ActivityText
      { activityElementText :: World -> IO String,
        activityElementIcon :: World -> IO Picture
      }
  | ActivityButton
      { activityElementName :: World -> IO String,
        activityElementIcon :: World -> IO Picture,
        activityElementIsEnable :: World -> IO Bool,
        activityButtonAction :: World -> IO World
      }
  | ActivityChoiceList
      { activityElementName :: World -> IO String,
        activityElementIcon :: World -> IO Picture,
        activityElementIsEnable :: World -> IO Bool,
        activityChoiceId :: String,
        activityChoices :: World -> IO [(String, World -> World)]
      }

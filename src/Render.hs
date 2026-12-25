module Render where

import Data.Fixed (mod')
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map

import Graphics.Gloss

import Types
import World
import VectorMath
import StringUtils
import ComponentUtils
import StringUtils

sector :: Float -> Float -> Float -> Picture
sector startAngle endAngle r = thickArc startAngle endAngle (r / 2) r

thickPath :: Float -> Path -> Picture
thickPath _ []  = Blank
thickPath w [p] = drawCap w p
thickPath w pts = Pictures (segments ++ joints)
  where
    pairs    = zip pts (tail pts)
    segments = map (uncurry (thickSegment w)) pairs
    joints   = map (drawCap w) pts

drawCap :: Float -> Point -> Picture
drawCap w (x, y) = Translate x y $ circleSolid (w / 2)

thickSegment :: Float -> Point -> Point -> Picture
thickSegment w (x1, y1) (x2, y2) =
  let dx    = x2 - x1
      dy    = y2 - y1
      len   = sqrt (dx * dx + dy * dy)
      angle = -(atan2 dy dx * 180 / pi)
      midX  = (x1 + x2) / 2
      midY  = (y1 + y2) / 2
  in if len == 0
     then Blank
     else Translate midX midY $ Rotate angle $ rectangleSolid len w

screenTopLeftCorner :: World -> Vector2 Float
screenTopLeftCorner w =
  let (screenX, screenY) = screenResolution w
  in Vector2 (fromIntegral (-screenX `div` 2)) (fromIntegral (screenY `div` 2))

screenTopRightCorner :: World -> Vector2 Float
screenTopRightCorner w =
  let (screenX, screenY) = screenResolution w
  in Vector2 (fromIntegral (screenX `div` 2)) (fromIntegral (screenY `div` 2))

screenBottomLeftCorner :: World -> Vector2 Float
screenBottomLeftCorner = negVec . screenTopRightCorner

screenBottomRightCorner :: World -> Vector2 Float
screenBottomRightCorner = negVec . screenTopLeftCorner

translateByVector :: Vector2 Float -> Picture -> Picture
translateByVector (Vector2 x y) = translate x y


circleRenderComponent :: Entity -> (World -> Color) -> Float -> Component
circleRenderComponent entity colorFunc radius = Component
  { componentEntity = entity
  , componentData = RenderData "Object" 0 False
  , componentPicture = DynamicPicture (
    \w _ ->
      let Just (TransformData pos _) = findTransformDataByEntity w entity
      in translateByVector pos $ color (colorFunc w) $ circleSolid radius
    )
  , componentUpdate = componentNothingUpdate
  }

spriteRenderComponent :: Entity -> String -> Component
spriteRenderComponent entity spriteName = spriteRenderComponentWithPost entity spriteName id

spriteRenderComponentWithPost :: Entity -> String -> (Picture -> Picture) -> Component
spriteRenderComponentWithPost entity spriteName postProcessing =
  Component
    { componentEntity = entity,
      componentData = RenderData "Object" 0 False,
      componentPicture =
        DynamicPicture
          ( \w _ ->
              let Just (TransformData pos _) = findTransformDataByEntity w entity
               in case getSprite w spriteName of
                    Just pic -> translateByVector pos $ postProcessing pic
                    Nothing -> mempty
          ),
      componentUpdate = componentNothingUpdate
    }

gridRenderComponent :: Entity -> Component
gridRenderComponent entity = Component
  { componentEntity = entity
  , componentData = RenderData "Background" (-5) False
  , componentPicture = StaticPicture $ let transparentWhite = makeColor 0.5 0.5 0.5 1
      in mconcat $ map (color transparentWhite) (
        (map (\x -> line [(x, -1000), (x, 1000)]) [-1000, -900 .. 1000]) ++ 
        (map (\y -> line [(-1000, y), (1000, y)]) [-1000, -900 .. 1000])
      )
  , componentUpdate = componentNothingUpdate
  }

tpsCounterRenderComponent :: Entity -> String -> Float -> Double -> Double -> Component
tpsCounterRenderComponent entity fps dt rate setTime = Component
  { componentEntity = entity
  , componentData = RenderData "Interface" 5 True
  , componentPicture = StaticPicture $ translate (-200) (200) $ scale 0.2 0.2 $ color white $ ((text ("Real TPS: " ++ fps)) <> (translate 0 (-100) $ text ("dt: " ++ show dt)))
  , componentUpdate = \newDt comp w ->
    let time = timePassed w - timePassed w `mod'` rate 
        (effFps, effDt) = if time /= setTime then (roundToStr 2 (1.0 / (if newDt == 0 then 1.0 else newDt)), newDt) else (fps, dt)
    in ( tpsCounterRenderComponent (componentEntity comp) effFps effDt rate time
      , []
      )
  }

displayDebugRenderComponent :: Entity -> Component
displayDebugRenderComponent entity = Component
  { componentEntity = entity
  , componentData = RenderData "Debug Menu" 9999 True
  , componentPicture = NoPicture
  , componentUpdate = \dt comp w ->
    let picture =
          if not $ debugMenu w
          then if debugShowFPS $ worldDebugSettings w
            then DynamicPictureIO (
              \w _ -> do
                let fpsRef = fpsStats $ worldPerformanceStats w
                fpsData <- readIORef fpsRef
                targetFps <- readIORef (lockFpsRef2 w)
                let fps = rCurrent fpsData
                    topLeftCorner = screenTopLeftCorner w `addVec` (Vector2 30 (-40))
                    (screenX, screenY) = screenResolution w
                    lines = ["FPS: " ++ (roundToStr 2 fps) ++ " / " ++ (roundToStr 2 (1 / targetFps))]
                    picture = mconcat $ map (
                        \(i, line) ->
                          translateByVector (topLeftCorner `addVec` (Vector2 0 (-60)) `addVec` ((Vector2 0 (-40)) `mulVec` i)) $ 
                          scale 0.2 0.2 $ color green $ text line
                      ) (zip [0..] lines)
                return picture
              )
            else NoPicture
          else DynamicPictureIO (
            \w _ -> do
              let fpsRef = fpsStats $ worldPerformanceStats w
                  Just (CameraData _ currentCameraScale) = findComponentDataByEntity w (worldActiveCamera w) CameraData
              fpsData <- readIORef fpsRef
              targetFps <- readIORef (lockFpsRef2 w)
              targetTps <- readIORef (lockFpsRef w)
              let fps = rCurrent fpsData
                  (Vector2 playerX playerY) = playerPosition $ worldPlayer w
                  topLeftCorner = screenTopLeftCorner w `addVec` (Vector2 30 (-40))
                  (screenX, screenY) = screenResolution w
                  (videoScreenX, videoScreenY) = videoResolution $ worldVideoSettings w
                  lines = 
                    [ "FPS: " ++ (roundToStr 2 fps) ++ " / " ++ (roundToStr 2 (1 / targetFps))
                    , "Entities: " ++ (show $ Map.size $ worldEntityComponents w) ++ "; Components: " ++ (show $ length (worldComponents_ w))
                    , "Screen: " ++ show screenX ++ "x" ++ show screenY ++ "; scale: " ++ roundToStr 3 currentCameraScale
                    , "Settings: " ++ show videoScreenX ++ "x" ++ show videoScreenY ++ "@" ++
                        (show $ videoRefreshRate $ worldVideoSettings $ w) ++
                        "; mode: " ++ (show $ videoScreenMode $ worldVideoSettings $ w) ++ "@" ++ (show $ videoSelectedMonitor $ worldVideoSettings $ w)
                    , "TPS: " ++ roundToStr 2 (tpsDisplay $ worldPerformanceStats w) ++ " / " ++ (show (targetTps))
                    , "dt: " ++ roundToStr 6 (dt)
                    , "Player @ " ++ (roundToStr 2 playerX) ++ ", " ++ (roundToStr 2 playerY)
                    ]
                  entityLines = map (
                    \ent -> "Entity #" ++ show (entityId ent) ++ " " ++ entityName ent 
                      ++ ", " ++ show (countComponentsByEntity w ent) ++ "c"
                    ) (take 10 $ Map.keys $ worldEntityComponents w)
                  
                  picture = mconcat $ map (
                      \(i, line) ->
                        translateByVector (topLeftCorner `addVec` (Vector2 0 (-60)) `addVec` ((Vector2 0 (-40)) `mulVec` i)) $ 
                        scale 0.2 0.2 $ color green $ text line
                    ) (zip [0..] lines)
                    ++ map (
                      \(i, line) ->
                        translateByVector (topLeftCorner `addVec` (Vector2 0 (-340)) `addVec` ((Vector2 0 (-20)) `mulVec` i)) $ 
                        scale 0.1 0.1 $ color green $ text line
                    ) (zip [0..] entityLines)
              
              pieChart <- if debugShowPieChart $ worldDebugSettings w then drawUpdateStatsPieChart w else return mempty
              return (picture <> pieChart)
            )
    in (comp { componentPicture = picture }, [])
  }

drawUpdateStatsPieChart :: World -> IO Picture
drawUpdateStatsPieChart w = do
  let pos = (screenBottomRightCorner w) `addVec` (Vector2 (-110) (110))
      radius = 100
      stats = updateStats $ worldPerformanceStats w
      colors = [yellow, cyan, magenta, rose, violet, azure, aquamarine, chartreuse, orange]
      numberFuncs =
        [ statsUpdateInputTime
        , statsUpdateAITime
        , statsUpdateMovementTime
        , statsUpdateCollisionsTime
        , statsUpdateLifetimeTime
        , statsUpdateScriptsTime
        , statsUpdateComponentsTime
        , statsHandleEventsTime]
      numbers = map (\x -> x stats) numberFuncs
      sum' = sum numbers
      lines = (:) ("Total: " ++ roundToStr 5 (sum' * 1000)) $ map (\(i, s) -> s ++ ": " ++ (roundToStr 5 (numbers !! i * 1000))) $
        zip [0..]
          [ "Input"
          , "AI"
          , "Movement"
          , "Collisions"
          , "Lifetime"
          , "Scripts"
          , "Components"
          , "Events"
          ]
      piePieces = if sum' == 0 then (mempty, 0) else
        foldr
        (\(i, num) (pic, cur) ->
          ( pic <> (color (colors !! i) $ sector (realToFrac $ cur / sum' * 360) (realToFrac $ (cur + num) / sum' * 360) radius)
          , num + cur)
        )
        (mempty, 0) $ zip [0..] numbers

  textPic <- (mconcat . map (
      \(i, line) ->
        translateByVector ((screenBottomRightCorner w) `addVec` (Vector2 (-40) (250)) `addVec` ((Vector2 0 (30)) `mulVec` (7 - fromIntegral i))) $ 
        color green $ line
    ) <$>) $ sequence $ map (
      \(i, x) -> do
        pic <- rightAlignedTextIO 0.15 x
        return (i, pic <> (if i == 0 then mempty else translate 20 8 $ color (colors !! (i - 1)) $ thickCircle 7 7))
      ) $ zip [0..] lines

  return $ (translateByVector pos $ fst piePieces) <> textPic



module Constants where

import Graphics.Gloss

backgroundColor :: Color
backgroundColor = makeColor 0.25 0.25 0.25 1

gameWindowTitle :: String
gameWindowTitle = "Human Survivors"

playerSpeed :: Float
playerSpeed = 200

cameraSpeed :: Float
cameraSpeed = 10

mainCameraScale :: Float
mainCameraScale = 2

fpsDisplayRefreshRate :: Double
fpsDisplayRefreshRate = 0.5

tpsDisplayRefreshRate :: Float
tpsDisplayRefreshRate = 0.5

-- for 1280x720
interfaceScaleBaseline :: Float
interfaceScaleBaseline = 1 / 720

enemyTag :: String
enemyTag = "Enemy"

wallTag :: String
wallTag = "Wall"

isWallTag :: String -> Bool
isWallTag = (==) wallTag

spritesRoot :: String
spritesRoot = "assets"

spriteList :: [String]
spriteList = ["vampire", "villager", "camera", "bullet"]

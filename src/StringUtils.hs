module StringUtils where

import Graphics.Gloss
import Graphics.UI.GLUT.Fonts (StrokeFont (Roman), fontHeight, stringWidth)
import Text.Printf

roundToStr :: (PrintfArg a) => Int -> a -> String
roundToStr = printf "%0.*f"

zeroFillInt :: Int -> Int -> String
zeroFillInt width num = printf "%0*d" width num

printList :: (Show a) => [a] -> IO ()
printList (a : as) = do
  putStrLn $ show a
  printList as
printList [] = return ()

getTextWidth :: String -> IO Float
getTextWidth str = do
  w <- stringWidth Roman str
  return (fromIntegral w)

getTextHeight :: String -> IO Float
getTextHeight _ = do
  h <- fontHeight Roman
  return h

centeredTextIO :: Float -> String -> IO Picture
centeredTextIO scaleFactor str = do
  rawW <- getTextWidth str
  rawH <- getTextHeight str
  let offsetX = -(rawW * scaleFactor) / 2
      offsetY = -(rawH * scaleFactor) / 2 * 0.67
  return $ translate offsetX offsetY $ scale scaleFactor scaleFactor $ text str

rightAlignedTextIO :: Float -> String -> IO Picture
rightAlignedTextIO scaleFactor str = do
  rawW <- getTextWidth str
  let offsetX = -(rawW * scaleFactor)
  return $ translate offsetX 0 $ scale scaleFactor scaleFactor $ text str

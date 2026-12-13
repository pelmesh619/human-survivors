module StringUtils where

import Text.Printf

import Graphics.UI.GLUT.Fonts (StrokeFont(Roman), stringWidth, fontHeight)

import Graphics.Gloss

roundToStr :: (PrintfArg a, Floating a) => Int -> a -> String
roundToStr = printf "%0.*f"

zeroFillInt :: Int -> Int -> String
zeroFillInt width num = printf "%0*d" width num

printList :: Show a => [a] -> IO ()
printList (a:[]) = putStrLn $ show a
printList (a:as) = do
  putStrLn $ show a
  printList as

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
    let offsetX = - (rawW * scaleFactor) / 2
        offsetY = - (rawH * scaleFactor) / 2 * 0.67
    return $ translate offsetX offsetY $ scale scaleFactor scaleFactor $ text str

rightAlignedTextIO :: Float -> String -> IO Picture
rightAlignedTextIO scaleFactor str = do
    rawW <- getTextWidth str
    let offsetX = - (rawW * scaleFactor)
    return $ translate offsetX 0 $ scale scaleFactor scaleFactor $ text str


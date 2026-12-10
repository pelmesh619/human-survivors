module StringUtils where

import Text.Printf

roundToStr :: (PrintfArg a, Floating a) => Int -> a -> String
roundToStr = printf "%0.*f"

printList :: Show a => [a] -> IO ()
printList (a:[]) = putStrLn $ show a
printList (a:as) = do
  putStrLn $ show a
  printList as

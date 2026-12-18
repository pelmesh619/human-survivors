module Utils.Utils where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import System.CPUTime
import GHC.Clock
import Text.Printf
import Control.Exception (evaluate)

import Types

unzipMap :: Map a (b, c) -> (Map a b, Map a c)
unzipMap m = (Map.map fst m, Map.map snd m)

forceWorldStructure :: World -> IO ()
forceWorldStructure w = do
  let entities = worldEntityComponents w

      entityCount = Map.size entities

      componentCount =
        sum $ map (length . entityComponents) (Map.elems entities)

  _ <- evaluate entityCount
  _ <- evaluate componentCount

  return ()

timeWorld :: String -> IO World -> IO (World, Double)
timeWorld name action = do
  start <- getMonotonicTimeNSec
  world <- action
  forceWorldStructure world

  end <- getMonotonicTimeNSec

  let elapsedMs =
        fromIntegral (end - start) / 1.0e9 :: Double

  -- if debugMenu world then printf "%s: %.6f ms\n" name elapsedMs else return ()

  return (world, elapsedMs)

timeWorldWithSmth
  :: String
  -> IO (World, [WorldEvent])
  -> IO (World, [WorldEvent], Double)
timeWorldWithSmth name action = do
  start <- getMonotonicTimeNSec

  (world, events) <- action

  forceWorldStructure world
  _ <- evaluate (length events)

  end <- getMonotonicTimeNSec

  let elapsedMs =
        fromIntegral (end - start) / 1.0e9 :: Double

  -- if debugMenu world then printf "%s: %.6f ms\n" name elapsedMs else return ()

  return (world, events, elapsedMs)

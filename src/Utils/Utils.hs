module Utils.Utils where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map

unzipMap :: Map a (b, c) -> (Map a b, Map a c)
unzipMap m = (Map.map fst m, Map.map snd m)

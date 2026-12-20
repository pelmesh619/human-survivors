module SpritePool where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map

import Graphics.Gloss
import Graphics.Gloss.Juicy (loadJuicyPNG)

import Constants

data SpritePool = SpritePool
  { sprites :: Map String Picture
  }

emptySpritePool :: SpritePool
emptySpritePool = SpritePool
  { sprites = Map.empty
  }

loadSprites :: IO SpritePool
loadSprites = helper spriteList emptySpritePool
  where
    helper :: [String] -> SpritePool -> IO SpritePool
    helper [] pool = return pool
    helper (s:ss) pool = do
      maybeSprite <- loadJuicyPNG (spritesRoot ++ "/" ++ s ++ ".png")
      case maybeSprite of
        (Just sprite) -> do
          let newPool = pool { sprites = Map.insert s sprite (sprites pool) }
          helper ss newPool
        _ -> do
          putStrLn ("Warning: sprite `" ++ s ++ "` was not found")
          return pool


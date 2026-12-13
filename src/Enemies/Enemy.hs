module Enemies.Enemy where

import Types

enemyTag :: String
enemyTag = "Enemy"

isEnemy :: EntityData -> Bool
isEnemy ed = enemyTag `elem` entityTags ed

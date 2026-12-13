module Enemies.Enemy where

import Types

enemyTag :: String
enemyTag = "Enemy"

isEnemy :: EntityData -> Bool
isEnemy ed = enemyTag `elem` entityTags ed

villagerAI entity =
  Component
    entity
    (AIData FleePlayer 100)
    NoPicture
    (\_ comp _ -> (comp, []))

guardAI entity =
  Component
    entity
    (AIData ChasePlayer 150)
    NoPicture
    (\_ comp _ -> (comp, []))

stupidAI entity =
  Component
    entity
    (AIData StandStill 150)
    NoPicture
    (\_ comp _ -> (comp, []))


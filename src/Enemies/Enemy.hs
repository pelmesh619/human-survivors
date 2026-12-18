module Enemies.Enemy where

import Types
import ComponentUtils
import Constants

isEnemy :: EntityData -> Bool
isEnemy ed = enemyTag `elem` entityTags ed

villagerAI entity =
  Component
    entity
    (AIData FleePlayer 30)
    NoPicture
    componentNothingUpdate

guardAI entity =
  Component
    entity
    (AIData ChasePlayer 150)
    NoPicture
    componentNothingUpdate

stupidAI entity =
  Component
    entity
    (AIData StandStill 150)
    NoPicture
    componentNothingUpdate


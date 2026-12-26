module Enemies.Enemy where

import ComponentUtils
import Constants
import Types
import World

isEnemy :: EntityData -> Bool
isEnemy ed = enemyTag `elem` entityTags ed

isEnemyEntity :: World -> Entity -> Bool
isEnemyEntity world entity =
  maybe False isEnemy (findEntityDataByEntity world entity)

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

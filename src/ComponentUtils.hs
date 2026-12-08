{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module ComponentUtils where

import Data.Data (toConstr)

import Types

class DummyConstruct a r where
  dummy :: a -> r

instance DummyConstruct ComponentData ComponentData where
  dummy x = x

instance DummyConstruct b r => DummyConstruct (a -> b) r where
  dummy f = dummy (f undefined)

isComponentDataMadeWith :: (DummyConstruct c ComponentData) => ComponentData -> c -> Bool
isComponentDataMadeWith val ctor = toConstr val == toConstr (dummy ctor :: ComponentData)

hasComponentData :: (DummyConstruct c ComponentData) => Component -> c -> Bool
hasComponentData comp ctor = isComponentDataMadeWith (componentData comp) ctor 

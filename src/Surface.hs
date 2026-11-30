{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveDataTypeable #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PartialTypeSignatures #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilyDependencies #-}

module Surface where

import Data.Data
import Data.SCargot.Repr (WellFormedSExpr (WFSAtom, WFSList))
import Formatting
import Marshall

data Surface f a
  = Rest
  | Note a
  | Then (Surface f a) (Surface f a)
  | While (Surface f a) (Surface f a)
  | Transform f (Surface f a)
  | ModifyAt Int f
  deriving (Show, Data)

data Key = MkKey String String
  deriving (Show, Data)

data Op
  = Transpose Int
  | DiaTranspose Int Key
  deriving (Show, Data)

ex2_13 = Rest `Then` Note "d3" `Then` Note "d4"

-- >>> ex2_13

main = do
  let egglogCode =
        wfsToDoc $
          WFSList $
            WFSAtom "datatype*"
              : [ gEgglogDataType @(Surface Op Int)
                , gEgglogDataType @Op
                , gEgglogDataType @Key
                ]
  writeFile "testSurface.egglog" $ show egglogCode

-- >>> main

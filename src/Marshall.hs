{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PartialTypeSignatures #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilyDependencies #-}

{- |
This module defines generic type and term encoding to and from s-expression. It is intened as a link between haskell and egglog on 1) term translation, and 2) datatype declaration

- to generate egglog datatype declaration, use `gEgglogDataType` on a collection of types and wrap it in "(datatype* ... )"

- to translate terms, use `toWFS` to go from haskell to egglog, and `fromWFS` to go from egglog to haskell.

to convert the s-expression to string, use `wfsToDoc` from the `Formatting` module.

Since egglog does not support custom parametrized types, the haskell types like @Tree (Maybe Int)@ will be translated as the string @Tree<Maybe<Int>>@.

Primitive type translation:

- haskell `Double`  -> egglog `f32`
- haskell `Int` -> egglog `i64`
- haskell `String` -> egglog `String` (instead of a list of char)
-}
module Marshall (
  gEgglogDataType,
  toWFS,
  fromWFS,
) where

import Control.Monad
import Control.Monad.State
import Data.Data hiding (TypeRep, typeOf, typeRep)
import Data.Maybe
import Data.SCargot.Repr
import Data.Tree (Tree (Node))
import Formatting
import Prettyprinter
import Relude.String (readMaybe)
import Type.Reflection
import Prelude

{- |
>>> wfsToDoc $ toWFS $ Node [1,2,3] [Node [1] [],Node [2,3] []]
(Node
  (:
    1
    (:
      2
      (:
        3
        [])))
  (:
    (Node
      (:
        1
        [])
      [])
    (:
      (Node
        (:
          2
          (:
            3
            []))
        [])
      [])))



>>> wfsToDoc $ toWFS $ ["Hi","There"]
(:
  "Hi"
  (:
    "There"
    []))
-}
toWFS :: forall a. (Data a) => a -> WellFormedSExpr String
toWFS x
  -- 1. Check for String first (handles both "" and "abc" properly)
  | Just (str :: String) <- cast x = WFSAtom (show str)
  | otherwise = case constrRep (toConstr x) of
      -- 2. Handle primitive literals
      IntConstr i   -> WFSAtom (show i)
      FloatConstr r -> WFSAtom (show (fromRational r :: Double))
      CharConstr c  -> WFSAtom (show c)
      -- 3. Handle algebraic data type constructors
      AlgConstr _   ->
        let name = unbracket $ showConstr (toConstr x)
            args = gmapQ toWFS x
         in if null args
              then WFSAtom name
              else WFSList (WFSAtom name : args)

unbracket :: String -> String
unbracket x
  | head x == '(' && last x == ')' = init . tail $ x
  | otherwise = x


{- |
>>> gtypeName @(Either String (Maybe (Tree Int)))
"Either<String><Maybe<Tree<i64>>>"

-}
gtypeName :: forall a. (Typeable a) => String
gtypeName = mkTypeName (typeRep @a)

primitiveToEgglog :: String -> String
primitiveToEgglog = \case
  "Int" -> "i64"
  "Double" -> "f32"
  x -> x

mkTypeName :: TypeRep a -> String
mkTypeName = \case
  (Con t) -> primitiveToEgglog (tyConName t)
  t@(App x y)
    | SomeTypeRep t == SomeTypeRep (typeRep @String) -> "String"
    | otherwise -> concat [mkTypeName x, "<", mkTypeName y, ">"]

{- |

>>> gtypeDef @([Int])
[("[]",[]),("(:)",["i64","List<i64>"])]

-}
gtypeDef :: forall a. (Data a) => [(String, [String])]
gtypeDef = map inspectConstr constrs
 where
  constrs :: [Constr]
  constrs = dataTypeConstrs (dataTypeOf (undefined :: a))

  inspectConstr :: Constr -> (String, [String])
  inspectConstr c = (showConstr c, fieldTypeNames)
   where
    -- Run gunfold in State to collect the SomeTypeRep of each field
    fieldReps :: [SomeTypeRep]
    fieldReps = execState (Data.Data.gunfold step return c :: State [SomeTypeRep] a) []

    fieldTypeNames :: [String]
    fieldTypeNames = map (\(SomeTypeRep rep) -> mkTypeName rep) fieldReps

  -- Called once per field of the constructor from left to right
  step :: forall b r. (Data b) => State [SomeTypeRep] (b -> r) -> State [SomeTypeRep] r
  step acc = do
    f <- acc
    modify (++ [SomeTypeRep (typeRep @b)])
    return (f (undefined :: b))

-- >>> wfsToDoc $ formatEgglogDataType "Maybe" [("Nothing",[]),("Just",["Int"])]
-- (Maybe
--   (Nothing)
--   (Just
--     Int))

formatEgglogDataType :: String -> [(String, [String])] -> WellFormedSExpr String
formatEgglogDataType tName variants =
  WFSList $ WFSAtom tName : map showVariants variants
 where
  showVariants (c, ts) = WFSList $ WFSAtom <$> c : ts

{- |
>>> wfsToDoc $ gEgglogDataType @(Tree Int)
(Tree<i64>
  (Node
    i64
    List<Tree<i64>>))
-}
gEgglogDataType :: forall a. (Data a) => WellFormedSExpr String
gEgglogDataType = formatEgglogDataType (gtypeName @a) (gtypeDef @a)

{- |
>>> fromWFS @(Tree [Int]) . toWFS $ Node [1,2,3] [Node [1] [],Node [2,3] []]
Just (Node {rootLabel = [1,2,3], subForest = [Node {rootLabel = [1], subForest = []},Node {rootLabel = [2,3], subForest = []}]})

-}
fromWFS :: forall a. (Data a) => WellFormedSExpr String -> Maybe a
fromWFS expr =
  -- 1. Handle primitive types (Int, Double, Bool, Char, etc.)
  case dataTypeRep (dataTypeOf (undefined :: a)) of
    IntRep -> case expr of
      WFSAtom s -> (readMaybe s :: Maybe Integer) >>= fromConstrMHelper
      _ -> Nothing
    FloatRep -> case expr of
      WFSAtom s -> (readMaybe s :: Maybe Double) >>= fromConstrMHelper
      _ -> Nothing
    CharRep -> case expr of
      WFSAtom [c] -> fromConstrMHelper c
      _ -> Nothing
    -- 2. Handle Algebraic Data Types (ADTs, Lists, Tuples, Records)
    AlgRep constrs -> case expr of
      -- Nullary constructor (e.g., "Nothing", "True", "[]")
      WFSAtom conName -> do
        con <- findConstr conName constrs
        evalStateT (fromConstrM parseNextField con) []

      -- Constructor with arguments (e.g., "(Just 42)", "(Person \"Alice\" 30)")
      WFSList (WFSAtom conName : args) -> do
        con <- findConstr conName constrs
        (val, leftover) <- runStateT (fromConstrM parseNextField con) args
        guard (null leftover) -- Ensure no extra unused S-expression elements remain
        return val
      _ -> Nothing
    NoRep -> Nothing
 where
  -- Helper to lift primitive values into a generic Constr
  fromConstrMHelper :: (Show x) => x -> Maybe a
  fromConstrMHelper x = do
    con <- readConstr (dataTypeOf (undefined :: a)) (show x)
    return (fromConstr con)

  -- Find a constructor by name, accounting for list/tuple syntax if needed
  findConstr :: String -> [Constr] -> Maybe Constr
  findConstr name cs = listToMaybe [c | c <- cs, unbracket (showConstr c) == name]

  -- Stateful field parser: pops one S-expression off the argument list per field
  parseNextField :: (Data d) => StateT [WellFormedSExpr String] Maybe d
  parseNextField = do
    args <- get
    case args of
      [] -> lift Nothing
      (x : xs) -> do
        put xs
        lift (fromWFS x)

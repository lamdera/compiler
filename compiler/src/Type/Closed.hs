{-# LANGUAGE BangPatterns, MagicHash, TemplateHaskell #-}
module Type.Closed
  ( isClosed
  , toVariable
  , openRecord
  , isSameRecord
  )
  where


import qualified Data.NonEmptyMap as NEM
import GHC.Exts (isTrue#, reallyUnsafePtrEquality#)
import System.IO.Unsafe (unsafeDupablePerformIO)

import qualified Array as A
import qualified Crash

import qualified AST.Prim.Fields as F
import qualified AST.Prim.Name as N
import qualified AST.Prim.TypeIndex as T
import qualified Elm.Interface as I
import Type.Variable
import qualified Type.UnionFind as UF


-- CLOSED TYPES
--
-- @LAMDERA An alias without type variables (`Model`, `Html Msg`) stands for a type
-- without type variables, and in an app that type is often huge: a page context, or a
-- record of translations with thousands of fields. Every annotation that mentions it built
-- a variable for each part of it, all the way down, to look at two or three of them.
--
-- So the variables of a closed type are built when something looks at them, one level at a
-- time, and a record without type variables (ClosedRec1) keeps its fields as types: reading
-- one field of 16,000 builds the variable for that field.
--
-- Building them late is safe because it is only allocation:
--
--   - there is no flex or rigid variable in them, so nothing to generalize or to copy. They
--     get outermostRank, which makeCopy returns as they are and adjustRank leaves alone,
--     and they are not in the pools, so it does not matter which pool is current by the
--     time they are built.
--   - each mention still gets variables of its own, like before, so an error in one place
--     (which turns the variable into Error) does not reach the others.



-- IS CLOSED


{-| Whether a type as written has no type variables. The body of an alias only has those
of its arguments, so it is not looked at.
-}
isClosed :: I.Type -> Bool
isClosed tipe =
  case tipe of
    I.TLambda x y ys    -> isClosed x && isClosed y && all isClosed ys
    I.TVar _            -> False
    I.TType  _ _ _ xs   -> A.foldr (\x rest -> isClosed x && rest) True xs
    I.TAlias _ _ _ xs _ -> A.foldr (\x rest -> isClosed x && rest) True xs
    I.TUnit             -> True
    I.TPair   a b       -> isClosed a && isClosed b
    I.TTriple a b c     -> isClosed a && isClosed b && isClosed c
    I.TEmpty            -> True
    I.TRecord fs        -> F.all isClosed fs
    I.TExtRec _ _       -> False



-- TO VARIABLE


toVariable :: I.Type -> IO Variable
toVariable =
  toVariableIn A.empty


-- The type can be the body of an alias, whose type variables stand for the arguments, which
-- are closed too.
toVariableIn :: A.Array Variable -> I.Type -> IO Variable
toVariableIn args tipe =
  case tipe of
    I.TVar index -> return (T.get index args)
    _            -> fresh (toContent args tipe)


toContent :: A.Array Variable -> I.Type -> Content
toContent args tipe =
  case tipe of
    I.TLambda x y ys  -> toFunction x y ys
    I.TVar _          -> $(Crash.crash 'toContent) "toVariableIn already has the variable"
    I.TType  h n m xs -> Structure (App1 h n m (A.map lazily xs))
    I.TUnit           -> Structure Unit1
    I.TPair   a b     -> Structure (Pair1 (lazily a) (lazily b))
    I.TTriple a b c   -> Structure (Triple1 (lazily a) (lazily b) (lazily c))
    I.TEmpty          -> Structure Empty1

    I.TAlias h n m xs aliased@(I.Aliased body) ->
      let
        argVars = A.map lazily xs
      in
      Alias h n m argVars aliased (later (toVariableIn argVars body))

    I.TRecord (F.Fields order fields) ->
      Structure $
        if A.isEmpty args
          then ClosedRec1 order fields
          else Record1 order (NEM.map lazily fields)

    I.TExtRec (F.Fields order fields) ext ->
      Structure (ExtRec1 order (NEM.map lazily fields) (T.get ext args))
  where
    lazily = later . toVariableIn args

    toFunction x y ys =
      Structure $ Fun1 (lazily x) $
        case ys of
          []   -> lazily y
          z:zs -> later (fresh (toFunction y z zs))


{-| The fields of a ClosedRec1, for when it is compared with all the fields of another
record.
-}
openRecord :: NEM.Map N.Name I.Type -> NEM.Map N.Name Variable
openRecord =
  NEM.map (later . toVariable)


{-| Whether they are the same value in memory, like the body of an alias met twice, and so
have the same fields without comparing any.
-}
isSameRecord :: NEM.Map N.Name I.Type -> NEM.Map N.Name I.Type -> Bool
isSameRecord !fields1 !fields2 =
  isTrue# (reallyUnsafePtrEquality# fields1 fields2)


fresh :: Content -> IO Variable
fresh content =
  UF.fresh (Descriptor content outermostRank noMark Nothing)


-- A variable is only looked at by the thread that type checks the module.
{-# NOINLINE later #-}
later :: IO Variable -> Variable
later =
  unsafeDupablePerformIO

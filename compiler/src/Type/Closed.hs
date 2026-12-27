{-# LANGUAGE BangPatterns, MagicHash, TemplateHaskell #-}
module Type.Closed
  ( isClosed
  , toVariable
  , build
  , toReadOnly
  , openRecord
  , isSameRecord
  , onlyUsed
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
-- time, and a record without type variables (TypeRec1) keeps its fields as types: reading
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
--
-- RECORDS OF AN ALIAS WITH TYPE VARIABLES
--
-- `type alias Translations msg = { ... }` has type variables, so its variables can not be
-- built late like that: they have to be in the pools. But its record can still keep its
-- fields as types (TypeRec1), with the variables that stand for the arguments of the alias.
-- Unify.fieldVariable builds the ones it looks at, with the rank of the record, and hands
-- them to the solver, which puts them in the current pool (Solve.introduceVars).
--
-- An alias has to use all its type variables, so the arguments are all there is to look at
-- in such a record to adjust its rank, to copy it, or to look for a cycle in it. When some
-- fields are taken away (Unify.unifyTypeExt), and for a record that is only a part of the
-- alias (toContent), that is made true again with onlyUsed.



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
      Structure (TypeRec1 order args fields)

    I.TExtRec (F.Fields order fields) ext ->
      Structure (ExtRec1 order (NEM.map lazily fields) (T.get ext args))
  where
    lazily = later . toPart

    -- `type alias At r = { r | at : { x : Int } }`: the body uses r, the record in it does not.
    -- With r it would not unify with the { x : Int } of an At that has another r.
    toPart part =
      case part of
        I.TRecord (F.Fields _ fields) ->
          do  used <- onlyUsed fields args
              toVariableIn used part

        _ ->
          toVariableIn args part

    toFunction x y ys =
      Structure $ Fun1 (lazily x) $
        case ys of
          []   -> lazily y
          z:zs -> later (fresh (toFunction y z zs))



-- BUILD


{-| The variables of a type over the variables in `args`. The ones it makes that can hold a
type variable are made with `register`, so they get a rank and are in a pool.
-}
build :: (Content -> IO Variable) -> A.Array Variable -> I.Type -> IO Variable
build register args =
    go
  where
    go tipe =
      case tipe of
        I.TLambda x y ys ->
          do  z  <- go x
              zs <- goLambda y ys
              register (Structure (Fun1 z zs))

        I.TVar index ->
          return (T.get index args)

        I.TType h n m xs ->
          do  argVars <- A.traverseIO go xs
              register (Structure (App1 h n m argVars))

        I.TAlias h n m xs aliased@(I.Aliased t) ->
          if isClosed tipe
            then toVariable tipe
            else
              do  argVars  <- A.traverseIO go xs
                  aliasVar <-
                    case t of
                      I.TRecord (F.Fields order fields) -> register (Structure (TypeRec1 order argVars fields))
                      _                                 -> build register argVars t
                  register (Alias h n m argVars aliased aliasVar)

        I.TUnit ->
          register (Structure Unit1)

        I.TPair a b ->
          do  aVar <- go a
              bVar <- go b
              register (Structure (Pair1 aVar bVar))

        I.TTriple a b c ->
          do  aVar <- go a
              bVar <- go b
              cVar <- go c
              register (Structure (Triple1 aVar bVar cVar))

        I.TEmpty ->
          register (Structure Empty1)

        I.TRecord (F.Fields order dict) ->
          do  fieldVars <- NEM.traverse go dict
              register (Structure (Record1 order fieldVars))

        I.TExtRec (F.Fields order dict) ext ->
          do  fieldVars <- NEM.traverse go dict
              let extVar = T.get ext args
              register (Structure (ExtRec1 order fieldVars extVar))

    goLambda x xs =
      case xs of
        []   -> go x
        y:ys ->
          do  z  <- go x
              zs <- goLambda y ys
              register (Structure (Fun1 z zs))


{-| Variables that are only read, to show a type in an error message, so they have no use for
a rank or a pool.
-}
toReadOnly :: A.Array Variable -> I.Type -> IO Variable
toReadOnly =
  build fresh



-- RECORDS


{-| The fields of a TypeRec1 without arguments, for when it is compared with all the fields of another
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


{-| The arguments for a record with these fields. The ones no field uses are replaced by a type
without type variables: `{ r | send : String -> r }` can be the record that `send : String
-> msg` is taken from, with r the other fields. If that still had msg, it would be a type
that contains itself.
-}
onlyUsed :: NEM.Map N.Name I.Type -> A.Array Variable -> IO (A.Array Variable)
onlyUsed fields args =
    if and used then return args
    else if or used then A.fromList <$> sequence (zipWith keep used vars)
    else return A.empty
  where
    vars = A.toList args
    used = zipWith (\i _ -> NEM.any (mentions (T.Index i)) fields) [0..] vars

    keep isUsed var =
      if isUsed then return var else fresh (Structure Unit1)


mentions :: T.Index -> I.Type -> Bool
mentions index tipe =
  case tipe of
    I.TLambda x y ys    -> go x || go y || any go ys
    I.TVar i            -> i == index
    I.TType  _ _ _ xs   -> A.foldr (\x rest -> go x || rest) False xs
    I.TAlias _ _ _ xs _ -> A.foldr (\x rest -> go x || rest) False xs
    I.TUnit             -> False
    I.TPair   a b       -> go a || go b
    I.TTriple a b c     -> go a || go b || go c
    I.TEmpty            -> False
    I.TRecord fs        -> F.any go fs
    I.TExtRec fs i      -> i == index || F.any go fs
  where
    go = mentions index


fresh :: Content -> IO Variable
fresh content =
  UF.fresh (Descriptor content outermostRank noMark Nothing)


-- A variable is only looked at by the thread that type checks the module.
{-# NOINLINE later #-}
later :: IO Variable -> Variable
later =
  unsafeDupablePerformIO

{-# LANGUAGE BangPatterns, OverloadedStrings #-}

module Test.CompilePerf where

{-| Regressions for the compile time work.

The type checker builds the types aliases stand for when something looks at them
(Type.Closed). That must give exactly the types upstream gives. These are the cases that
went wrong while getting there, and the ones that keep it lazy.

-}

import qualified Data.Map as Map
import qualified Data.Text as T
import qualified System.Directory as Dir
import qualified System.Mem as Mem
import System.FilePath ((</>))

import EasyTest
import Lamdera hiding ((&))
import Test.Helpers

import qualified Array as A
import qualified AST.Prim.Fields as F
import qualified AST.Prim.TypeIndex as TI
import qualified AST.Prim.TypeMask as M
import qualified Data.NonEmptyMap as NEM
import qualified Elm.ModuleName as ModuleName
import qualified Elm.Package as Pkg
import qualified Type.Closed as Closed
import qualified Type.Type as Type
import qualified Type.UnionFind as UF
import qualified Type.Unify as Unify
import qualified Lamdera.Compat.Canonical as Can -- @LAMDERA the Elm 0.19.3 shapes, see Lamdera.Compat.Canonical
import qualified Lamdera.Compat.Convert as Convert
import qualified AST.Prim.Name as N
import qualified AST.Prim.TypeName as TN
import qualified AST.Prim.TypeVar as TV
import qualified Elm.Interface as I
import qualified File
import qualified Lamdera.Compile
import qualified Test.ElmiTypeTable


all = EasyTest.run suite


suite :: Test ()
suite = tests
  [ scope "reading a field of a record builds the type of that field, not of the others" $ do
      record <- io $ Closed.toVariable (bigRecord (error "looked at a field that is not read"))
      access <- io $ recordWith "read"
      answer <- io $ Unify.unify record access
      expect (isOk answer)

  , scope "a record is the same as itself without looking at its fields" $ do
      let I.TAlias _ _ _ _ (I.Aliased body) = bigRecord (error "looked at a field to compare a record with itself")
      record1 <- io $ Closed.toVariable body
      record2 <- io $ Closed.toVariable body
      answer <- io $ Unify.unify record1 record2
      expect (isOk answer)

  , scope "two records are compared field by field" $ do
      record <- io $ Closed.toVariable (bigRecord intType)
      same <- io $ Closed.toVariable (expanded (bigRecord intType))
      other <- io $ Closed.toVariable (expanded (bigRecord I.TUnit))
      sameAnswer <- io $ Unify.unify record same
      expect (isOk sameAnswer)
      again <- io $ Closed.toVariable (bigRecord intType)
      otherAnswer <- io $ Unify.unify again other
      expect (not (isOk otherAnswer))

  , scope "a field that is not there is not found" $ do
      record <- io $ Closed.toVariable (bigRecord intType)
      access <- io $ recordWith "missing"
      answer <- io $ Unify.unify record access
      expect (not (isOk answer))

  , scope "reading a field of a record with type variables does not look at the others" $ do
      msg <- io Type.mkFlexAny
      record <- io $ mention msg (bigOpenRecord [("other", error "looked at a field that is not read")])
      access <- io $ recordWith "read"
      answer <- io $ Unify.unify record access
      expect (isOk answer)

  , scope "two uses of a record with type variables compare the arguments, not the fields" $ do
      let I.TAlias _ _ _ _ (I.Aliased body) = bigOpenRecord [("other", error "looked at a field to compare a record with itself")]
          !(I.TRecord (F.Fields order fields)) = body
          use arg = UF.fresh $ Type.Descriptor (Type.Structure (Type.TypeRec1 order (A.from1 arg) fields)) Type.outermostRank Type.noMark Nothing
      msg <- io Type.mkFlexAny
      int <- io $ Closed.toVariable intType
      unit <- io $ Closed.toVariable I.TUnit
      asInt <- io $ use int
      asMsg <- io $ use msg
      same <- io $ Unify.unify asMsg asInt
      expect (isOk same)
      -- msg is Int now
      different <- io $ Unify.unify msg unit
      expect (not (isOk different))

  , scope "two uses of a record with type variables and other arguments do not match" $ do
      -- a mismatch shows both records, so this one looks at every field
      int <- io $ Closed.toVariable intType
      unit <- io $ Closed.toVariable I.TUnit
      let big = bigOpenRecord [("other", intType)]
      asInt <- io $ mention int big
      asUnit <- io $ mention unit big
      answer <- io $ Unify.unify asInt asUnit
      expect (not (isOk answer))

  , scope "the other fields only keep the arguments they use" $ do
      -- after `{ r | send : a }` took the only field that has msg, r must not have msg: r can
      -- be what msg stands for
      msg <- io Type.mkFlexAny
      int <- io Type.mkFlexAny
      let fields = NEM.fromList ("name", intType) [("n", I.TVar (TI.Index 1))]
      args <- io $ Closed.onlyUsed fields (A.from2 msg int)
      expectEqual 2 (A.size args)
      sameInt <- io $ UF.equivalent int (A.get 1 args)
      expect sameInt
      sameMsg <- io $ UF.equivalent msg (A.get 0 args)
      expect (not sameMsg)
      none <- io $ Closed.onlyUsed (NEM.singleton "name" intType) (A.from2 msg int)
      expect (A.isEmpty none)

  , scope "benchmark: 1,000 uses of a record of 8,000 fields with a type variable" $ do
      -- `type alias Translations msg = { ... }` as an argument of many functions, each reading
      -- one field. Building the whole record for each use allocates gigabytes, this takes a few
      -- megabytes. Allocation rather than time, as it is the same on every run.
      let big = bigOpenRecord [ (N.fromChars ("k" ++ show i), intType) | i <- [1 .. 8000 :: Int] ]
          use _ = do
            msg <- Type.mkFlexAny
            record <- mention msg big
            access <- recordWith "k4000"
            isOk <$> Unify.unify record access
      _ <- io $ use (0 :: Int)
      before <- io Mem.getAllocationCounter
      answers <- io $ mapM use [1 .. 1000 :: Int]
      expect (and answers)
      after <- io Mem.getAllocationCounter
      let megabytes = fromIntegral (before - after) `div` (1024 * 1024) :: Int
      if megabytes < 100 then ok else crash ("allocated " ++ show megabytes ++ "MB")

  , scope "an alias inside an alias body keeps the argument of each use" $
      -- `Html a` inside `Wrap a` is written with a type variable, so the same written
      -- alias stands for `Html Msg1` in one annotation and `Html Msg2` in the next. An
      -- early AliasCache keyed it by the written arguments and gave get2's interface
      -- `Html Msg2` with the real type `Node Msg1`.
      let
        project = "./test/scenario-compile-perf"

        setup = do
          rmdir project
          Dir.createDirectoryIfMissing True (project </> "src")
          Dir.copyFile "./test/scenario-empty-elm-init/elm.json" (project </> "elm.json")
          writeUtf8 (project </> "src/Wrapped.elm") wrappedModule
          writeUtf8 (project </> "src/Main.elm") mainModule

        cleanup _ =
          rmdir project

        test _ = do
          ioSilenced $ do
            Lamdera.unsetEnv "LOVR"
            Lamdera.unsetEnv "LTEST"
            Lamdera.unsetEnv "LDEBUG"
            Lamdera.Compile.makeDev project ["src/Main.elm"]

          elmiM <- io $ Test.ElmiTypeTable.findFile (project </> "elm-stuff") "Wrapped.elmi"
          elmi <- maybe (crash "Wrapped.elmi was not written") pure elmiM
          ifaceM <- io $ File.readBytes I.dInterface elmi
          iface <- maybe (crash "Wrapped.elmi could not be read back") pure ifaceM

          let htmlUses name =
                -- @LAMDERA the annotation in the Elm 0.19.3 shapes (Lamdera.Compat.Convert)
                case Convert.fromAnnotation Convert.noNames <$> Map.lookup (N.fromChars name) (I._values iface) of
                  Just (Can.Forall _ t) -> htmlAliases t
                  Nothing -> []

          scope "get1 sees Html Msg1 = Node Msg1" $ do
            expect (not (null (htmlUses "get1")))
            expectEqual [] [ u | u@(arg, real) <- htmlUses "get1", arg /= "Msg1" || real /= "Msg1" ]

          scope "get2 sees Html Msg2 = Node Msg2" $ do
            expect (not (null (htmlUses "get2")))
            expectEqual [] [ u | u@(arg, real) <- htmlUses "get2", arg /= "Msg2" || real /= "Msg2" ]
      in
      using setup cleanup test

  , scope "an expanded alias body merged into an older variable keeps its rank" $
      -- Reduced from elm-pages' Test.PagesProgram, which 1.5.0 failed to compile with
      -- "index out of bounds (3,3)". The first let makes `config` a record at the rank
      -- of `run`. In the second let, `Plat.update config` expands Config's deferred body
      -- (Type.Unify.forceDeferred) and merges it into that record. The solver then
      -- introduced the expanded variables at the inner let's rank, which raised the
      -- merged class back to it. `b` is only reachable through that class, so the inner
      -- generalize left the class at the inner rank, but did not generalize it, as its
      -- representative (`config`'s record) is not in the inner pool. Generalizing `run`
      -- then met a variable with a rank above its pool's (Type.Solve.poolToRankTable).
      let
        project = "./test/scenario-compile-perf-rank"

        setup = do
          rmdir project
          Dir.createDirectoryIfMissing True (project </> "src")
          Dir.copyFile "./test/scenario-empty-elm-init/elm.json" (project </> "elm.json")
          writeUtf8 (project </> "src/Plat.elm") rankPlatModule
          writeUtf8 (project </> "src/Main.elm") rankMainModule

        cleanup _ =
          rmdir project

        test _ = do
          io $ do
            Lamdera.unsetEnv "LOVR"
            Lamdera.unsetEnv "LTEST"
            Lamdera.unsetEnv "LDEBUG"
          actual <- catchOutput $ Lamdera.Compile.makeDev project ["src/Main.elm"]
          expectTextDoesNotContain actual "index out of bounds"
          expectTextContains actual "Success! Compiled 2 modules."
      in
      using setup cleanup test

  , scope "closed parts of an alias argument hold no variables of the enclosing alias" $
      -- 1.5.0 crashed on Annotated with "b [rank = 1]" in Type.Solve.isGeneric (1.4.0
      -- compiles all of these). In `Panel {} b`, Panel's body is built with b in its
      -- argument dict, and `Slot (Maybe a)` in it has closed arguments (`Maybe {}`).
      -- Their `{}` part was left Deferred with Panel's argument dict, b included, and
      -- the deferred `{}` has the outermost rank. Unifying `Slot (Maybe {})` with
      -- `fill`'s `Slot (Maybe a)` put it in the current pool, and rank adjustment
      -- through it lowered b to the outermost rank, so b was never generalized. A rigid
      -- b crashed isGeneric; a flexible one stayed monomorphic, so Pattern's `label`
      -- could not be used at two types.
      let
        project = "./test/scenario-compile-perf-closed-args"

        setup = do
          rmdir project
          Dir.createDirectoryIfMissing True (project </> "src")
          Dir.copyFile "./test/scenario-empty-elm-init/elm.json" (project </> "elm.json")
          mapM_ (\(name, source) -> writeUtf8 (project </> "src" </> name) source) closedArgsModules

        cleanup _ =
          rmdir project

        make file = do
          io $ do
            Lamdera.unsetEnv "LOVR"
            Lamdera.unsetEnv "LTEST"
            Lamdera.unsetEnv "LDEBUG"
          catchOutput $ Lamdera.Compile.makeDev project ["src" </> file]

        test _ = do
          scope "the variants compile" $ do
            actual <- make "Main.elm"
            expectTextDoesNotContain actual "compiler bug"
            expectTextContains actual "Success! Compiled 7 modules."

          scope "a mismatch is reported as a type error" $ do
            actual <- make "Mismatch.elm"
            expectTextDoesNotContain actual "compiler bug"
            expectTextContains actual "TYPE MISMATCH"
            expectTextContains actual "This `fill` call produces:"

          scope "unannotated uses get the types 1.4.0 infers" $ do
            actual <- make "Inferred.elm"
            expectTextDoesNotContain actual "compiler bug"
            -- Elm 0.19.4's own checker shows the constructor's argument with Panel expanded, see
            -- unifyFlex in Type.Unify.
            expectTextContains actual "( Wrap b -> Panel {} b"
            expectTextContains actual ", { r | slot : Slot (Maybe a) } -> ()"
      in
      using setup cleanup test
  ]


-- `type alias Big = { read : Int, other : ... }`
bigRecord :: I.Type -> I.Type
bigRecord other =
  I.TAlias (ModuleName.Canonical Pkg.dummyName "Main") "Big" M.record A.empty $
    I.Aliased (I.TRecord (F.fromUnordered (NEM.fromList ("read", intType) [("other", other)])))


-- `type alias BigOpen msg = { read : Int, send : msg, ... }`, used as `BigOpen msg`
bigOpenRecord :: [(N.Name, I.Type)] -> I.Type
bigOpenRecord others =
  I.TAlias (ModuleName.Canonical Pkg.dummyName "Main") "BigOpen" M.record (A.from1 (I.TVar (TI.Index 0))) $
    I.Aliased (I.TRecord (F.fromUnordered (NEM.fromList ("read", intType) (("send", I.TVar (TI.Index 0)) : others))))


-- a use of a type in an annotation, with its type variable
mention :: Type.Variable -> I.Type -> IO Type.Variable
mention msg =
  Closed.build
    (\content -> UF.fresh (Type.Descriptor content Type.outermostRank Type.noMark Nothing))
    (A.from1 msg)


-- the record itself, built again
expanded :: I.Type -> I.Type
expanded tipe =
  case tipe of
    I.TAlias _ _ _ _ (I.Aliased (I.TRecord fields)) -> I.TRecord (F.map id fields)
    _ -> tipe


intType :: I.Type
intType =
  I.TType ModuleName.basics "Int" M.int A.empty


-- { r | name : a }
recordWith :: N.Name -> IO Type.Variable
recordWith name =
  case F.unordered of
    F.Order order -> do
      field <- Type.mkFlexAny
      rest <- Type.mkFlexAny
      UF.fresh $ Type.Descriptor (Type.Structure (Type.ExtRec1 order (NEM.singleton name field) rest)) Type.outermostRank Type.noMark Nothing


isOk :: Unify.Answer -> Bool
isOk answer =
  case answer of
    Unify.Ok _ -> True
    Unify.Err _ _ _ -> False


-- (argument, argument of Node in the real type) of every `Html x` in a type
htmlAliases :: Can.Type -> [(String, String)]
htmlAliases tipe =
  case tipe of
    Can.TAlias _ name [(_, arg)] (Can.Filled real@(Can.TType _ node [nodeArg])) | TN.nameToChars name == "Html" && TN.nameToChars node == "Node" ->
      (typeName arg, typeName nodeArg) : htmlAliases real

    -- @LAMDERA since Elm 0.19.4 an alias carries the body it was declared with, so the
    -- real type of `Html x` is that body with x put in
    Can.TAlias h name args@[(param, _)] (Can.Holey (Can.TType home node [Can.TVar v])) | TN.nameToChars name == "Html" && TN.nameToChars node == "Node" && v == param ->
      htmlAliases (Can.TAlias h name args (Can.Filled (Can.TType home node (fmap snd args))))

    Can.TAlias _ _ args aliasType ->
      concatMap (htmlAliases . snd) args ++
        case aliasType of
          Can.Filled t -> htmlAliases t
          -- @LAMDERA a declared body (Elm 0.19.4) is over the alias's own parameters:
          -- put this use's arguments in, so `Html a` inside `Wrap Msg1` is `Html Msg1`
          Can.Holey t -> htmlAliases (substitute (Map.fromList args) t)

    Can.TLambda a b -> htmlAliases a ++ htmlAliases b
    Can.TType _ _ args -> concatMap htmlAliases args
    Can.TRecord fields _ -> concatMap (\(Can.FieldType _ t) -> htmlAliases t) (Map.elems fields)
    Can.TPair a b -> htmlAliases a ++ htmlAliases b
    Can.TTriple a b c -> htmlAliases a ++ htmlAliases b ++ htmlAliases c
    Can.TUnit -> []
    Can.TVar _ -> []


-- @LAMDERA the variables of a declared alias body replaced by an alias use's arguments.
-- A nested alias's declared body is over its own parameters, so it is left alone.
substitute :: Map.Map TV.Var Can.Type -> Can.Type -> Can.Type
substitute sub tipe =
  case tipe of
    Can.TVar v -> Map.findWithDefault tipe v sub
    Can.TLambda a b -> Can.TLambda (substitute sub a) (substitute sub b)
    Can.TType h n args -> Can.TType h n (map (substitute sub) args)
    Can.TRecord fields ext -> Can.TRecord (fmap (\(Can.FieldType i t) -> Can.FieldType i (substitute sub t)) fields) ext
    Can.TUnit -> Can.TUnit
    Can.TPair a b -> Can.TPair (substitute sub a) (substitute sub b)
    Can.TTriple a b c -> Can.TTriple (substitute sub a) (substitute sub b) (substitute sub c)
    Can.TAlias h n args aliasType ->
      Can.TAlias h n (fmap (fmap (substitute sub)) args) $
        case aliasType of
          Can.Filled t -> Can.Filled (substitute sub t)
          Can.Holey t -> Can.Holey t


typeName :: Can.Type -> String
typeName tipe =
  case tipe of
    Can.TType _ name _ -> TN.nameToChars name
    _ -> "?"


wrappedModule :: T.Text
wrappedModule =
  T.unlines
    [ "module Wrapped exposing (..)"
    , ""
    , "import Html exposing (Html)"
    , ""
    , "type Msg1 = M1"
    , ""
    , "type Msg2 = M2"
    , ""
    , "type alias Wrap a = { inner : Html a, n : Int }"
    , ""
    , "get1 : Wrap Msg1 -> Wrap Msg1"
    , "get1 w = { w | n = 1 }"
    , ""
    , "get2 : Wrap Msg2 -> Wrap Msg2"
    , "get2 w = { w | n = 2 }"
    ]


mainModule :: T.Text
mainModule =
  T.unlines
    [ "module Main exposing (main)"
    , ""
    , "import Html"
    , "import Wrapped"
    , ""
    , "main = Html.text (String.fromInt (Wrapped.get2 { inner = Html.text \"\", n = 0 }).n)"
    ]


rankPlatModule :: T.Text
rankPlatModule =
  T.unlines
    [ "module Plat exposing (Config, update)"
    , ""
    , "type alias Config a b ="
    , "    { toRoute : String -> a"
    , "    , other : b -> a"
    , "    }"
    , ""
    , "update : Config a b -> Int"
    , "update config ="
    , "    0"
    ]


rankMainModule :: T.Text
rankMainModule =
  T.unlines
    [ "module Main exposing (main)"
    , ""
    , "import Html"
    , "import Plat"
    , ""
    , "run config ="
    , "    let"
    , "        route ="
    , "            config.toRoute \"\""
    , "    in"
    , "    let"
    , "        n ="
    , "            Plat.update config"
    , "    in"
    , "    n"
    , ""
    , "main ="
    , "    Html.text (String.fromInt (run { toRoute = String.length, other = identity }))"
    ]


closedArgsModules :: [(FilePath, T.Text)]
closedArgsModules =
  [ ( "Panel.elm"
    , T.unlines
        [ "module Panel exposing (..)"
        , ""
        , "type alias Slot a ="
        , "    { item : a }"
        , ""
        , "type alias Panel a b ="
        , "    { label : b"
        , "    , slot : Slot (Maybe a)"
        , "    }"
        , ""
        , "type alias Inner a ="
        , "    Slot (Maybe a)"
        , ""
        , "type alias Panel2 a b ="
        , "    { label : b"
        , "    , inner : Inner a"
        , "    }"
        , ""
        , "type Wrap b"
        , "    = Wrap (Panel {} b)"
        , ""
        , "fill : { r | slot : Slot (Maybe a) } -> ()"
        , "fill _ ="
        , "    ()"
        , ""
        , "fillInner : { r | inner : Inner a } -> ()"
        , "fillInner _ ="
        , "    ()"
        ]
    )
  , ( "Annotated.elm"
    , T.unlines
        [ "module Annotated exposing (view)"
        , ""
        , "import Panel exposing (..)"
        , ""
        , "view : Panel {} b -> ()"
        , "view panel ="
        , "    fill panel"
        ]
    )
  , ( "LetAnnotated.elm"
    , T.unlines
        [ "module LetAnnotated exposing (both)"
        , ""
        , "import Panel exposing (..)"
        , ""
        , "both : ( (), () )"
        , "both ="
        , "    let"
        , "        view : Panel {} b -> ()"
        , "        view panel ="
        , "            fill panel"
        , "    in"
        , "    ( view { label = 1, slot = { item = Nothing } }, view { label = \"one\", slot = { item = Nothing } } )"
        ]
    )
  , ( "Nested.elm"
    , T.unlines
        [ "module Nested exposing (view)"
        , ""
        , "import Panel exposing (..)"
        , ""
        , "view : Panel2 {} b -> ()"
        , "view panel ="
        , "    fillInner panel"
        ]
    )
  , ( "RecordArg.elm"
    , T.unlines
        [ "module RecordArg exposing (label)"
        , ""
        , "import Panel exposing (..)"
        , ""
        , "label : Panel { n : Int } b -> b"
        , "label panel ="
        , "    let"
        , "        _ ="
        , "            fill panel"
        , "    in"
        , "    panel.label"
        ]
    )
  , ( "Pattern.elm"
    , T.unlines
        [ "module Pattern exposing (labels)"
        , ""
        , "import Panel exposing (..)"
        , ""
        , "labels : ( Int, String )"
        , "labels ="
        , "    let"
        , "        label w ="
        , "            case w of"
        , "                Wrap panel ->"
        , "                    let"
        , "                        _ ="
        , "                            fill panel"
        , "                    in"
        , "                    panel.label"
        , "    in"
        , "    ( label (Wrap { label = 1, slot = { item = Nothing } })"
        , "    , label (Wrap { label = \"one\", slot = { item = Nothing } })"
        , "    )"
        ]
    )
  , ( "Main.elm"
    , T.unlines
        [ "module Main exposing (all)"
        , ""
        , "import Annotated"
        , "import LetAnnotated"
        , "import Nested"
        , "import Pattern"
        , "import RecordArg"
        , ""
        , "all ="
        , "    ( Annotated.view, LetAnnotated.both, ( Nested.view, Pattern.labels, RecordArg.label ) )"
        ]
    )
  , ( "Mismatch.elm"
    , T.unlines
        [ "module Mismatch exposing (view)"
        , ""
        , "import Panel exposing (..)"
        , ""
        , "view : Panel {} b -> Int"
        , "view panel ="
        , "    fill panel"
        ]
    )
  , ( "Inferred.elm"
    , T.unlines
        [ "module Inferred exposing (reveal)"
        , ""
        , "import Panel exposing (..)"
        , ""
        , "unwrap w ="
        , "    case w of"
        , "        Wrap panel ->"
        , "            let"
        , "                _ ="
        , "                    fill panel"
        , "            in"
        , "            panel"
        , ""
        , "view panel ="
        , "    fill panel"
        , ""
        , "reveal : ()"
        , "reveal ="
        , "    ( unwrap, view )"
        ]
    )
  ]

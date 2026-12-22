{- MANUALLY FORMATTED -}
module Compiler.Lamdera.Injections exposing
  ( Mode(..)
  , inject
  , isEnv
  , modeFromFile
  )


{- @LAMDERA What the Lamdera compiler adds to a project's modules before it compiles
them, a port of Lamdera.Wire3.Interfaces.modifyModul (extra/Lamdera/Wire3/Interfaces.hs):

  - `type Mode = Production | Development` and `mode` in Env.elm;
  - w3_encode_T, w3_decode_T and w3_unsafe_decode_T for each type T, so code naming
    them compiles. The compiler then generates the real codecs, this worker does not:
    here they crash if they are called.

Without these the REPL rejects modules that `lamdera live` accepts, and if Types.elm
imports one (directly or not), Lamdera.Repl.Interface does not compile and none of
fem, bem, ... are in scope.
-}


import Compiler.AST.Source as Src
import Compiler.Data.Name as Name
import Compiler.Reporting.Annotation as A
import Extra.Type.List as MList exposing (TList)


type Mode
  = Production
  | Development


{-| From the text of elm-stuff/lamdera/.lamdera-mode, as in Lamdera.getEnvMode: anything
but "Production", a missing file (read as "") included, is Development.
-}
modeFromFile : String -> Mode
modeFromFile text =
  if text == "Production" then Production else Development


isEnv : Src.Module -> Bool
isEnv modul =
  Src.getName modul == "Env"


inject : Mode -> Src.Module -> Src.Module
inject mode modul =
  let withStubs = addWireStubs modul in
  if isEnv modul then addEnvMode mode withStubs else withStubs



-- ENV MODE


addEnvMode : Mode -> Src.Module -> Src.Module
addEnvMode mode (Src.Module name (A.At exportsRegion exports) imports values unions aliases binops effects) =
  let
    modeName =
      case mode of
        Production -> "Production"
        Development -> "Development"

    modeValue =
      at (Src.Value (at "mode") [] (at (Src.Var Src.CapVar modeName)) Nothing)

    modeUnion =
      at (Src.Union (at "Mode") [] [ (at "Production", []), (at "Development", []) ])

    isModeValue (A.At _ (Src.Value (A.At _ valueName) _ _ _)) =
      valueName == "mode"

    isModeUnion (A.At _ (Src.Union (A.At _ unionName) _ _)) =
      unionName == "Mode"

    isModeExport exposed =
      case exposed of
        Src.Lower (A.At _ lower) -> lower == "mode"
        Src.Upper (A.At _ upper) _ -> upper == "Mode"
        Src.Operator _ _ -> False

    newExports =
      case exports of
        Src.Open ->
          Src.Open

        Src.Explicit exposed ->
          Src.Explicit <|
            Src.Lower (at "mode")
              :: Src.Upper (at "Mode") (Src.Public A.zero)
              :: MList.filter (not << isModeExport) exposed
  in
  Src.Module
    name
    (A.At exportsRegion newExports)
    imports
    (modeValue :: MList.filter (not << isModeValue) values)
    (if MList.any isModeUnion unions then unions else modeUnion :: unions)
    aliases
    binops
    effects



-- WIRE STUBS


addWireStubs : Src.Module -> Src.Module
addWireStubs (Src.Module name (A.At exportsRegion exports) imports values unions aliases binops effects) =
  let
    unionStubs (A.At _ (Src.Union (A.At _ unionName) tvars _)) =
      stubsFor unionName (MList.length tvars)

    aliasStubs (A.At _ (Src.Alias (A.At _ aliasName) tvars (A.At _ tipe))) =
      case tipe of
        Src.TLambda _ _ -> []
        _ -> stubsFor aliasName (MList.length tvars)

    stubs =
      MList.concatMap unionStubs unions ++ MList.concatMap aliasStubs aliases

    newExports =
      case exports of
        Src.Open -> Src.Open
        Src.Explicit exposed -> Src.Explicit (exposed ++ MList.map (\(stubName, _) -> Src.Lower (at stubName)) stubs)
  in
  Src.Module
    name
    (A.At exportsRegion newExports)
    imports
    (values ++ MList.map Tuple.second stubs)
    unions
    aliases
    binops
    effects


stubsFor : Name.Name -> Int -> TList (Name.Name, A.Located Src.Value)
stubsFor typeName numParams =
  MList.map
    (\prefix -> (prefix ++ typeName, stub (prefix ++ typeName) numParams))
    [ "w3_encode_", "w3_decode_", "w3_unsafe_decode_" ]


stub : Name.Name -> Int -> A.Located Src.Value
stub name numParams =
  let
    params =
      MList.map (\i -> at (Src.PVar ("_w3_p" ++ String.fromInt i))) (List.range 0 (numParams - 1))

    message =
      name ++ " is not available in the REPL"
  in
  at <|
    Src.Value
      (at name)
      params
      (at (Src.Call (at (Src.VarQual Src.LowVar "Debug" "todo")) [ at (Src.Str message) ]))
      Nothing


at : a -> A.Located a
at =
  A.At A.zero

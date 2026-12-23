{-# LANGUAGE OverloadedStrings #-}

module Test.WireSchema where

{-| The wire schema (Lamdera.WireSchema): compiles test/scenario-wire-schema in dev and
--optimize modes with the direct codecs, and with the Elm codecs (LAMDERA_WIRE3_DIRECT=0),
and compares the schema each build writes with the scenario's expected.json.

expected.json has VERSION for the compiler's version. After a deliberate change to the
format or the codecs, it is what the build wrote. A change to the format that decoders can't
read also needs a new `version` (see Lamdera.WireSchema).
-}

import qualified Data.Map as Map
import qualified Data.Text as T
import System.FilePath ((</>))

import Lamdera
import EasyTest
import Test.ElmHome (seedElmHome)
import Test.Helpers

import Make (Flags(..))
import qualified Make
import qualified Elm.Package as Pkg
import qualified Ext.Common
import qualified Lamdera.Relative
import qualified Lamdera.Version
import qualified Lamdera.WireSchema


suite :: Test ()
suite =
  tests
    [ scope "not a Lamdera app: no schema" $
        expectEqual Nothing (Lamdera.WireSchema.fromNodes Pkg.dummyName Map.empty)
    , scope "the schema a build writes, dev" $ runScenario False Nothing
    , scope "the schema a build writes, --optimize" $ runScenario True Nothing
    , scope "the schema a build writes, Elm codecs" $ runScenario False (Just "0")
    ]


runScenario :: Bool -> Maybe String -> Test ()
runScenario optimize direct = do
  project <- io $ Lamdera.Relative.requireDir "test/scenario-wire-schema"
  let elmStuff = project </> "elm-stuff"

  _ <- ioSilenced $ do
    rmdir elmStuff
    seedElmHome project (project </> "elm-home")
    withEnvVars ([ ("ELM_HOME", project </> "elm-home") ] ++ maybe [] (\d -> [("LAMDERA_WIRE3_DIRECT", d)]) direct) $
      Ext.Common.withProjectRoot project $
        Make.run ["src/Main.elm"] $
          Make.Flags
            { _debug = False
            , _optimize = optimize
            , _output = Just (Make.JS "elm-stuff/app.js")
            , _report = Nothing
            , _docs = Nothing
            , _noWire = False
            , _optimizeLegible = False
            , _esm = False
            }

  writtenM <- io $ readUtf8Text (Lamdera.WireSchema.schemaPath project)
  expectedM <- io $ readUtf8Text (project </> "expected.json")
  io $ rmdir elmStuff
  case (writtenM, expectedM) of
    (Just written, Just expected) ->
      expectEqualTextTrimmed
        (T.replace "VERSION" (T.pack Lamdera.Version.short) expected)
        written

    (Nothing, _) -> crash "the build wrote no schema"
    (_, Nothing) -> crash "no expected.json"

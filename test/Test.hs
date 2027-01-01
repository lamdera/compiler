{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Test where

import Control.Monad.Except (catchError)
import Control.Exception (catch, SomeException)

import qualified System.Directory as Dir
import System.FilePath ((</>))

import EasyTest
import Lamdera
import qualified Test.Snapshot
import qualified Test.Lamdera
import qualified Test.Caching
import qualified Test.BinaryCounts
import qualified Test.ElmiTypeTable
import qualified Test.CompilePerf
import qualified Test.UnfinishedBuild
import qualified Test.LiveMemory
import qualified Test.HotPatch
import qualified Test.LiveStylesheets
import qualified Test.Cores
import qualified Test.Check
import qualified Test.Wire
import qualified Test.WireGolden
import qualified Test.WireSchema
import qualified Test.CLI
import qualified Test.LiveServe
import qualified Test.LiveTimeline
import qualified Test.MultiVersion
import qualified Test.PackageProblem
import qualified Test.PrintFailure
import qualified Test.PackageCache
import qualified Test.ReplWorker
import qualified Test.Ext.ElmPages.Check
import qualified Test.Ext.Filewatch
import qualified Test.TypeHashes
import qualified Test.JsOutput
import qualified Test.Upstream0194
import qualified Test.MsgLogContext
import qualified Test.BackendCrash
import qualified Test.StringSurrogates
import qualified Test.DrawOrder
import qualified Test.ViewCrash
import qualified Test.WebGL
import qualified Test.BackwardsCompat
import qualified Test.EasyTestSpinner

import qualified Test.Lamdera.Evergreen.TestMigrationHarness
import qualified Test.Lamdera.Evergreen.TestMigrationGenerator

import Test.Helpers

import qualified Make
import Make (Flags(..))

import qualified Lamdera.Compile
import qualified Lamdera.Evaluate
import qualified Lamdera.CLI.Check
import qualified Lamdera.CLI.Deploy

import Ext.Common (trackedForkIO, bash)
import qualified Ext.Common
import qualified Ext.Query.Canonical

import Develop


{-

1. Put the following into ~/.ghci

:set -fbyte-code
:set -fobject-code
:def rr const $ return $ unlines [":r","Test.target"]
:set prompt "\ESC[34mλ: \ESC[m"

Last line is optional, but it's cool! Lambda prompt!

2. Run `stack ghci`

3. Then a feedback loop goes as follows;

  - Make changes to Haskell Wire code
  - Run `:rr` to recompile + typecheck and auto-run Test.target
  - fix any issues, then :rr again
  - if you want to recompile without running, do :r

Easier to change the target definition than constantly adjust the :def!

Press up arrow to get history of prior commands.


### Debugging


λ: :set -fbreak-on-error    -- break on exceptions
λ: :trace checkProjectCompiles  -- some function to trace
Stopped at <exception thrown>
_exception :: e = _

We've stopped at an exception. Let's try to look at the code with :list.

[<exception thrown>] λ: :list
Unable to list source for <exception thrown>
Try :back then :list
Because the exception happened in Prelude.head, we can't look at the source directly. But as GHCi informs us, we can go :back and try to list what happened before in the trace.

[<exception thrown>] λ: :back
Logged breakpoint at Broken.hs:2:23-42
_result :: [Integer]
[-1: Broken.hs:2:23-42] λ: :list
1
2  main = print $ head $ filter odd [2, 4, 6]
3
In the terminal, the offending expression filter odd [2, 4, 6] is highlighted in bold font. So this is the expression that evaluated to the empty list in this case.

For more information on how to use the GHCi debugger, see the GHC User's Guide.

-}

-- Current target for ghci :rr command. See ~/.ghci config file, which should contain
-- something like `:def rr const $ return $ unlines [":r","Test.target"]`

target = Test.all

checkProject = do
  let (p, v) = ("~/dev/test/lamdera-init", "1")

  Lamdera.remove (p </> "src/Evergreen/Migrate/V" ++ v ++ ".elm")
  Lamdera.rmdir (p </> "src/Evergreen/V" ++ v)

  Ext.Common.setProjectRoot p
  -- Dir.withCurrentDirectory p $ Lamdera.CLI.Check.run () (Lamdera.CLI.Check.Flags { Lamdera.CLI.Check._destructiveMigration = True })
  Dir.withCurrentDirectory p $ Lamdera.CLI.Check.run_ `catch` (\(err :: SomeException) -> pure ())


checkProjectCompiles = do
  setEnv "LDEBUG" "1"
  let
    root = "~/dev/test/lamdera-init"
    scaffold = "src/Frontend.elm"
  Ext.Common.setProjectRoot root
  Lamdera.Compile.makeDev root [scaffold]


{- Dynamic testing of lamdera live with managed thread kill + reload -}
liveReloadLive = do
  setEnv "LDEBUG" "1"
  setEnv "EXPERIMENTAL" "1"
  let p = "test/scenario-alltypes"
  trackedForkIO "Test.liveReloadLive" $ Develop.runWithRoot p (Develop.Flags Nothing Nothing False False False False Nothing)

  -- Doing this actually makes no sense in the :rr context, as the thread is long-running so it's the same as
  -- disabling the ENV vars mid-run! But leaving it here as a reminder, because it _does_ pollute the ENV
  -- if we don't cleanup and then move on to use the same ghci session for other things!
  -- unsetEnv "LOVR"
  -- unsetEnv "LDEBUG"

all =
  EasyTest.run allTests

rerun seed =
  EasyTest.rerun seed allTests

rerunJust label =
  EasyTest.rerunOnly 0 label allTests

rerunOnly seed label =
  EasyTest.rerunOnly seed label allTests

allTests =
  tests
    [ tests []
    , scope "Test.Lamdera -> " $ Test.Lamdera.suite
    , scope "Test.Snapshot -> " $ Test.Snapshot.suite
    , scope "Test.Wire -> " $ Test.Wire.suite
    , scope "Test.WireGolden -> " $ Test.WireGolden.suite
    , scope "Test.WireSchema -> " $ Test.WireSchema.suite
    , scope "Test.CLI -> " $ Test.CLI.suite
    , scope "Test.LiveServe -> " $ Test.LiveServe.suite
    , scope "Test.LiveTimeline -> " $ Test.LiveTimeline.suite
    , scope "Test.MultiVersion -> " $ Test.MultiVersion.suite
    , scope "Test.Caching -> " $ Test.Caching.suite
    , scope "Test.Ext.ElmPages.Check -> " $ Test.Ext.ElmPages.Check.suite
    , scope "Test.Ext.Filewatch -> " $ Test.Ext.Filewatch.suite
    , scope "Test.TypeHashes -> " $ Test.TypeHashes.suite
    , scope "Test.Check -> " $ Test.Check.suite
    , scope "Test.PackageProblem -> " $ Test.PackageProblem.suite
    , scope "Test.PrintFailure -> " $ Test.PrintFailure.suite
    , scope "Test.PackageCache -> " $ Test.PackageCache.suite
    , scope "Test.ReplWorker -> " $ Test.ReplWorker.suite
    , scope "Lamdera.Evergreen.TestMigrationHarness -> " $ Test.Lamdera.Evergreen.TestMigrationHarness.suite
    , scope "Lamdera.Evergreen.TestMigrationGenerator -> " $ Test.Lamdera.Evergreen.TestMigrationGenerator.suite
    , scope "Test.WebGL -> " $ Test.WebGL.suite
    , scope "Test.JsOutput -> " $ Test.JsOutput.suite
    , scope "Test.Upstream0194 -> " $ Test.Upstream0194.suite
    , scope "Test.MsgLogContext -> " $ Test.MsgLogContext.suite
    , scope "Test.BackendCrash -> " $ Test.BackendCrash.suite
    , scope "Test.StringSurrogates -> " $ Test.StringSurrogates.suite
    , scope "Test.DrawOrder -> " $ Test.DrawOrder.suite
    , scope "Test.ViewCrash -> " $ Test.ViewCrash.suite
    , scope "Test.BackwardsCompat -> " $ Test.BackwardsCompat.suite
    , scope "Test.BinaryCounts -> " $ Test.BinaryCounts.suite
    , scope "Test.ElmiTypeTable -> " $ Test.ElmiTypeTable.suite
    , scope "Test.CompilePerf -> " $ Test.CompilePerf.suite
    , scope "Test.UnfinishedBuild -> " $ Test.UnfinishedBuild.suite
    , scope "Test.LiveMemory -> " $ Test.LiveMemory.suite
    , scope "Test.HotPatch -> " $ Test.HotPatch.suite
    , scope "Test.LiveStylesheets -> " $ Test.LiveStylesheets.suite
    , scope "Test.Cores -> " $ Test.Cores.suite
    , scope "Test.EasyTestSpinner -> " $ Test.EasyTestSpinner.suite
    ]

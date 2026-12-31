{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Test.UnfinishedBuild where

{-| A build that was killed after it wrote some modules and before it wrote d.dat, see
UNFINISHED BUILDS in Elm.Details. The next one has to give what a build from scratch does.
-}

import qualified Data.ByteString as BS
import qualified Data.List as List
import qualified Data.NonEmptyList as NE
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified System.Directory as Dir
import System.FilePath ((</>))
import NeatInterpolation

import EasyTest
import Lamdera hiding ((&))
import Test.Helpers

import qualified AST.Prim.Module as Module
import qualified Build
import qualified Elm.Details as Details
import qualified Ext.Common
import qualified Reporting
import qualified Reporting.Exit as Exit
import qualified Reporting.Task as Task
import qualified Root as R


all = EasyTest.run suite


suite :: Test ()
suite =
  let
    setup = do
      dir <- Dir.makeAbsolute "./test/scenario-unfinished-build"
      writeProject dir
      pure dir

    test dir =
      let
        build = io $ buildModules dir

        isUnfinished = io $ do
          stuff <- R.getStuff (R.fromFilePath dir)
          Dir.doesFileExist (R.unfinished stuff)

        -- edit Value, and stop as if killed once Value was written: the rest is from before,
        -- d.dat too
        cutShort before after = do
          stuff <- io $ R.getStuff (R.fromFilePath dir)
          let folder = R.stuffToFilePath stuff
          files <- io $ readAll folder
          io $ editValue dir before after
          _ <- build
          io $ do
            mapM_ (\(name, bytes) -> BS.writeFile (folder </> name) bytes) (filter (not . List.isPrefixOf "Value." . fst) files)
            Details.begin stuff
      in
      do  scope "a build that ends leaves no mark" $ do
            result <- build
            expectEqual (Right everything) result
            expectEqual False =<< isUnfinished

          scope "the next build finds the error in a module the killed one did not get to" $ do
            cutShort "value : Int\nvalue =\n    1" "value : String\nvalue =\n    \"one\""
            result <- build
            expect (isLeft result)
            expectEqual False =<< isUnfinished

          scope "and it stays an error" $ do
            result <- build
            expect (isLeft result)

          scope "without an error, every module compiles once" $ do
            io $ editValue dir "value : String\nvalue =\n    \"one\"" "value : Int\nvalue =\n    1"
            fixed <- build
            expect (not (isLeft fixed))
            cutShort "    1" "    2"
            result <- build
            expectEqual (Right everything) result
            again <- build
            expectEqual (Right Set.empty) again
  in
  using setup rmdir test



-- BUILD


{-| The modules that compiled, or the error. -}
buildModules :: FilePath -> IO (Either String (Set.Set String))
buildModules dir = do
  result <-
    Ext.Common.withProjectRoot dir $
    R.withRootLock (R.fromFilePath dir) $ \writer stuff ->
      Task.run $
        do  let root = R.fromFilePath dir
            details <- Task.eio Exit.ReactorBadDetails $ Details.load writer Reporting.silent root stuff
            Task.eio Exit.ReactorBadBuild $ Build.fromPaths writer Reporting.silent root stuff details (NE.List (dir </> "src" </> "Main.elm") [])
  pure $
    case result of
      Right artifacts -> Right $ Set.fromList [ Module.toChars name | Build.Fresh name _ _ <- Build._modules artifacts ]
      Left exit -> Left (Exit.toString (Exit.reactorToReport exit))


readAll :: FilePath -> IO [(FilePath, BS.ByteString)]
readAll folder = do
  names <- Dir.listDirectory folder
  mapM (\name -> (,) name <$> BS.readFile (folder </> name)) names


isLeft :: Either a b -> Bool
isLeft e =
  case e of
    Left _ -> True
    Right _ -> False



-- PROJECT


writeProject :: FilePath -> IO ()
writeProject dir = do
  rmdir dir
  Dir.createDirectoryIfMissing True (dir </> "src")
  writeUtf8 (dir </> "elm.json") elmJson
  mapM_ (\(name, source) -> writeUtf8 (dir </> "src" </> T.unpack name <> ".elm") source) sources


editValue :: FilePath -> T.Text -> T.Text -> IO ()
editValue dir before after = do
  let path = dir </> "src" </> "Value.elm"
  source <- readUtf8Text path
  case source of
    Just content | T.isInfixOf before content -> do
      -- mtimes are compared for equality, but make sure a fast edit still moves it
      sleep 10
      writeUtf8 path (T.replace before after content)
    _ ->
      error $ "cannot find the text to edit in " ++ path ++ ": " ++ T.unpack before


everything :: Set.Set String
everything =
  Set.fromList (map (T.unpack . fst) sources)


sources :: [(T.Text, T.Text)]
sources =
  [ ("Main", mainModule)
  , ("Double", doubleModule)
  , ("Value", valueModule)
  ]


mainModule :: T.Text
mainModule = [text|
module Main exposing (main)

import Double
import Html


main =
    Html.text (String.fromInt Double.double)
|]


doubleModule :: T.Text
doubleModule = [text|
module Double exposing (double)

import Value


double : Int
double =
    Value.value * 2
|]


valueModule :: T.Text
valueModule = [text|
module Value exposing (value)


value : Int
value =
    1
|]


elmJson :: T.Text
elmJson = [text|
{
    "type": "application",
    "source-directories": [
        "src"
    ],
    "elm-version": "0.19.3",
    "dependencies": {
        "direct": {
            "elm/browser": "1.0.2",
            "elm/bytes": "1.0.8",
            "elm/core": "1.0.5",
            "elm/html": "1.0.1",
            "elm/url": "1.0.0",
            "lamdera/codecs": "1.0.0",
            "lamdera/core": "1.0.0"
        },
        "indirect": {
            "elm/file": "1.0.5",
            "elm/http": "2.0.0",
            "elm/json": "1.1.4",
            "elm/time": "1.0.0",
            "elm/virtual-dom": "1.0.5"
        }
    },
    "test-dependencies": {
        "direct": {},
        "indirect": {}
    }
}
|]

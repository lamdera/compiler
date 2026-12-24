{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}

module Test.Recompile where

{-| Which modules compile again after an edit (Elm.Uses, and STILL CURRENT in Build).

A small app is edited one thing at a time. After every edit:

  - the modules that compile are exactly the ones the edit can make a difference to,
  - what is in elm-stuff then is, byte for byte, what compiling everything from scratch
    gives, and an edit that breaks a module is an error in both.

The second one is what matters most. A module that should have compiled again and did not
is wrong without anyone being told.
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
      dir <- Dir.makeAbsolute "./test/scenario-recompile"
      scratch <- Dir.makeAbsolute "./test/scenario-recompile-scratch"
      writeProject dir sources
      pure (dir, scratch)

    cleanup (dir, scratch) = do
      rmdir dir
      rmdir scratch

    test (dir, scratch) =
      let
        build = buildModules dir "src/Main.elm"

        edit edits = io $ mapM_ (\(name, before, after) -> editModule dir name before after) edits

        fromScratch = do
          names <- Dir.listDirectory (dir </> "src")
          files <- mapM (\name -> (,) (T.pack name) <$> BS.readFile (dir </> "src" </> name)) names
          writeProject scratch []
          mapM_ (\(name, bytes) -> BS.writeFile (scratch </> "src" </> T.unpack name) bytes) files
          buildModules scratch "src/Main.elm"

        isCurrent = do
          outdated <- io $ differences dir scratch
          expectEqual [] outdated

        -- make the edits, and expect these modules to compile
        step label edits expected = scope label $ do
          edit edits
          result <- io build
          whole <- io fromScratch
          expectEqual (Right (Set.fromList expected)) result
          expectEqual (Right everything) whole
          isCurrent

        -- make an edit of Helpers, and stop as if killed after Helpers was written: the rest is
        -- from before, d.dat too
        cutShort change = do
          stuff <- io $ stuffDir dir
          before <- io $ readAll stuff
          edit [change]
          _ <- io build
          io $ do
            mapM_ (\(name, bytes) -> BS.writeFile (stuff </> name) bytes) (filter (not . List.isPrefixOf "Helpers." . fst) before)
            root <- R.getStuff (R.fromFilePath dir)
            writeFile (R.unfinished root) ""
          result <- io build
          expectEqual (Right (Set.fromList ["Helpers", "Open", "Prefix", "Qualified"])) result
          _ <- io fromScratch
          isCurrent
          again <- io build
          expectEqual (Right Set.empty) again

        -- make edits that are an error, and undo them
        breaks label edits = scope label $ do
          edit edits
          result <- io build
          whole <- io fromScratch
          expect (isLeft whole)
          expect (isLeft result)
          edit [ (name, after, before) | (name, before, after) <- reverse edits ]
          again <- io build
          expect (not (isLeft again))
          _ <- io fromScratch
          isCurrent
      in
      do  step "the first build compiles everything" [] (Set.toList everything)
          step "then nothing" [] []

          -- VALUES

          step "another body: only that module"
            [("Helpers", "s ++ \"!\"", "s ++ \"?\"")]
            ["Helpers"]

          step "a new value: the modules where its name can mean something, not the one that imports it qualified"
            [("Helpers", "unused : Int", "another : Int\nanother =\n    2\n\n\nunused : Int")]
            ["Helpers", "Open", "Prefix"]

          step "a value nobody uses, with another type"
            [("Helpers", "unused : Int\nunused =\n    1", "unused : String\nunused =\n    \"\"")]
            ["Helpers"]

          step "a value with another type: the modules that use it"
            [("Helpers", "helper : String -> String\nhelper s =\n    s ++ \"?\"", "helper : a -> a\nhelper s =\n    s")]
            ["Helpers", "Open", "Prefix", "Qualified"]

          breaks "a new value with a name that another import has under the same prefix"
            [("Helpers", "another : Int\nanother", "more : Int\nmore")]

          -- RECORDS

          step "a new field: the modules that need all of the record, not the ones that read a field of it"
            [ ("Texts", "title : String", "title : String\n    , extra : Int")
            , ("Texts", "title = \"title\"", "title = \"title\"\n    , extra = 1")
            , ("Whole", "title = texts.title", "title = texts.title\n    , extra = texts.extra")
            ]
            ["Texts", "Context", "Whole"]

          breaks "a new field, where the record is written out in full"
            [ ("Texts", "title : String", "title : String\n    , surprise : Int")
            , ("Texts", "title = \"title\"", "title = \"title\"\n    , surprise = 1")
            ]

          step "a field with another type: the modules that read it"
            [ ("Texts", "greet : String -> String", "greet : Int -> String")
            , ("Texts", "\\name -> \"hello \" ++ name", "\\n -> \"hello \" ++ String.fromInt n")
            ]
            ["Texts", "Context", "Whole"]

          -- Page has a Context, and does not import Texts
          breaks "a field with another type, read in a module that does not import the record"
            [ ("Texts", "title : String", "title : Int")
            , ("Texts", "title = \"title\"", "title = 1")
            ]

          breaks "a field with another name"
            [ ("Texts", "body : String", "text : String")
            , ("Texts", "body = \"body\"", "text = \"body\"")
            , ("Whole", "body = texts.body", "text = texts.text")
            ]

          -- RECORDS WITH A TYPE VARIABLE
          --
          -- Sender reads `send`, the only field with the variable at first, so all the others
          -- were looked at to find that out (Type.Closed.onlyUsed)

          step "a new field with the type variable, when there was none but the one that is read"
            [ ("Letters", "footer : String", "footer : String\n    , copies : List msg")
            , ("Letters", "footer = \"footer\"", "footer = \"footer\"\n    , copies = []")
            ]
            ["Letters", "Sender"]

          step "a new field without it, when there is another one with it"
            [ ("Letters", "footer : String", "footer : String\n    , title : String")
            , ("Letters", "footer = \"footer\"", "footer = \"footer\"\n    , title = \"title\"")
            ]
            ["Letters"]

          step "the other field with the type variable does not have it any more"
            [("Letters", "copies : List msg", "copies : List Int")]
            ["Letters", "Sender"]

          -- TYPES

          step "a new constructor: the modules that use one, not the one that only names the type"
            [ ("Kinds", "| Two Int", "| Two Int\n    | Three")
            , ("Patterns", "        One ->", "        Three ->\n            \"three\"\n\n        One ->")
            ]
            ["Kinds", "Patterns", "Wildcard"]

          breaks "a new constructor, where a case has a branch for each"
            [("Kinds", "| Two Int", "| Two Int\n    | Four")]

          breaks "an alias of another type"
            [("Kinds", "type alias Size =\n    Int", "type alias Size =\n    String")]

          breaks "an alias that becomes a custom type"
            [("Kinds", "type alias Size =\n    Int", "type Size\n    = Size Int")]

          breaks "a type that is not exposed any more"
            [("Kinds", "Kind(..), Size, first", "Kind(..), first")]

          breaks "a type with another number of arguments"
            [("Kinds", "type alias Size =\n    Int", "type alias Size a =\n    a")]

          -- OTHER BUILDS

          scope "a module that was not in the build where its import changed" $ do
            io $ writeUtf8 (dir </> "src/Second.elm") second
            first <- io $ buildModules dir "src/Second.elm"
            expectEqual (Right (Set.fromList ["Second"])) first
            edit [("Texts", "extra : Int", "extra : Float")]
            main <- io build
            expectEqual (Right (Set.fromList ["Texts", "Context", "Whole"])) main
            unaffected <- io $ buildModules dir "src/Second.elm"
            expectEqual (Right Set.empty) unaffected
            edit [("Texts", "body : String", "body : Int"), ("Texts", "body = \"body\"", "body = 1"), ("Other", "texts.body", "String.fromInt texts.body")]
            _ <- io build
            affected <- io $ buildModules dir "src/Second.elm"
            expect (isLeft affected)
            edit [("Texts", "body : Int", "body : String"), ("Texts", "body = 1", "body = \"body\""), ("Other", "String.fromInt texts.body", "texts.body")]
            _ <- io build
            io $ Dir.removeFile (dir </> "src/Second.elm")

          scope "after a build that was cut short, what it did not get to" $
            cutShort ("Helpers", "helper : a -> a", "helper : String -> String")

          scope "after a build that was cut short, when the one before it was the first" $ do
            io $ Dir.removeDirectoryRecursive (dir </> "elm-stuff")
            first <- io build
            expectEqual (Right everything) first
            cutShort ("Helpers", "helper : String -> String", "helper : a -> a")

          scope "without what was noted, a module compiles again when an import changes" $ do
            io $ do
              stuff <- stuffDir dir
              files <- Dir.listDirectory stuff
              mapM_ (\name -> Dir.removeFile (stuff </> name)) (filter (List.isSuffixOf ".elmu") files)
            edit [("Helpers", "another : Int\nanother", "different : Int\ndifferent")]
            result <- io build
            expectEqual (Right (Set.fromList ["Helpers", "Open", "Prefix", "Qualified"])) result
  in
  using setup cleanup test



-- BUILD


{-| The modules that compiled, or the error. -}
buildModules :: FilePath -> FilePath -> IO (Either String (Set.Set String))
buildModules dir path = do
  result <-
    Ext.Common.withProjectRoot dir $
    R.withRootLock (R.fromFilePath dir) $ \writer stuff ->
      Task.run $
        do  let root = R.fromFilePath dir
            details <- Task.eio Exit.ReactorBadDetails $ Details.load writer Reporting.silent root stuff
            Task.eio Exit.ReactorBadBuild $ Build.fromPaths writer Reporting.silent root stuff details (NE.List (dir </> path) [])
  pure $
    case result of
      Right artifacts -> Right $ Set.fromList [ Module.toChars name | Build.Fresh name _ _ <- Build._modules artifacts ]
      Left exit -> Left (Exit.toString (Exit.reactorToReport exit))


stuffDir :: FilePath -> IO FilePath
stuffDir dir =
  R.stuffToFilePath <$> R.getStuff (R.fromFilePath dir)


{-| The artifacts of the second project that are not the same in the first. -}
differences :: FilePath -> FilePath -> IO [FilePath]
differences dir scratch = do
  stuff <- stuffDir dir
  expected <- stuffDir scratch
  names <- filter isArtifact <$> Dir.listDirectory expected
  outdated <- mapM (isDifferent stuff expected) names
  pure [ name | (name, True) <- zip names outdated ]
  where
    isArtifact name = any (`List.isSuffixOf` name) [".elmi", ".elmo", ".elmu"]

    isDifferent stuff expected name = do
      exists <- Dir.doesFileExist (stuff </> name)
      if exists
        then (/=) <$> BS.readFile (stuff </> name) <*> BS.readFile (expected </> name)
        else pure True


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


writeProject :: FilePath -> [(T.Text, T.Text)] -> IO ()
writeProject dir files = do
  rmdir dir
  Dir.createDirectoryIfMissing True (dir </> "src")
  writeUtf8 (dir </> "elm.json") elmJson
  mapM_ (\(name, source) -> writeUtf8 (dir </> "src" </> T.unpack name <> ".elm") source) files


editModule :: FilePath -> T.Text -> T.Text -> T.Text -> IO ()
editModule dir name before after = do
  let path = dir </> "src" </> T.unpack name <> ".elm"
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
  , ("Texts", textsModule)
  , ("Context", contextModule)
  , ("Page", pageModule)
  , ("Other", otherModule)
  , ("Whole", wholeModule)
  , ("Letters", lettersModule)
  , ("Sender", senderModule)
  , ("Kinds", kindsModule)
  , ("Patterns", patternsModule)
  , ("Wildcard", wildcardModule)
  , ("Signature", signatureModule)
  , ("Helpers", helpersModule)
  , ("MoreHelpers", moreHelpersModule)
  , ("Open", openModule)
  , ("Qualified", qualifiedModule)
  , ("Prefix", prefixModule)
  ]


mainModule :: T.Text
mainModule = [text|
module Main exposing (main)

import Context
import Html
import Kinds
import Open
import Other
import Page
import Patterns
import Prefix
import Qualified
import Sender
import Signature
import Texts
import Whole
import Wildcard


main =
    Html.text
        (String.concat
            [ Page.view Context.start
            , Other.body (Whole.copy Texts.english)
            , Patterns.toText (Signature.same Kinds.first)
            , Wildcard.toText Kinds.first
            , Signature.size 1
            , Signature.size Sender.count
            , Open.text
            , Qualified.text
            , Prefix.text
            ]
        )
|]


textsModule :: T.Text
textsModule = [text|
module Texts exposing (Texts, english)


type alias Texts =
    { title : String
    , body : String
    , greet : String -> String
    }


english : Texts
english =
    { title = "title"
    , body = "body"
    , greet = \name -> "hello " ++ name
    }
|]


contextModule :: T.Text
contextModule = [text|
module Context exposing (Context, start)

import Texts exposing (Texts)


type alias Context =
    { texts : Texts
    , user : String
    }


start : Context
start =
    { texts = Texts.english
    , user = "me"
    }
|]


pageModule :: T.Text
pageModule = [text|
module Page exposing (view)

import Context exposing (Context)


view : Context -> String
view context =
    context.texts.title ++ context.user
|]


otherModule :: T.Text
otherModule = [text|
module Other exposing (body)

import Texts exposing (Texts)


body : Texts -> String
body texts =
    texts.body
|]


wholeModule :: T.Text
wholeModule = [text|
module Whole exposing (copy)

import Texts exposing (Texts)


copy : Texts -> Texts
copy texts =
    { title = texts.title
    , body = texts.body
    , greet = texts.greet
    }
|]


lettersModule :: T.Text
lettersModule = [text|
module Letters exposing (Letters, english)


type alias Letters msg =
    { header : String
    , footer : String
    , send : List msg
    }


english : Letters msg
english =
    { header = "header"
    , footer = "footer"
    , send = []
    }
|]


senderModule :: T.Text
senderModule = [text|
module Sender exposing (count)

import Letters


count : Int
count =
    List.length Letters.english.send
|]


kindsModule :: T.Text
kindsModule = [text|
module Kinds exposing (Kind(..), Size, first)


type Kind
    = One
    | Two Int


type alias Size =
    Int


first : Kind
first =
    One
|]


patternsModule :: T.Text
patternsModule = [text|
module Patterns exposing (toText)

import Kinds exposing (Kind(..))


toText : Kind -> String
toText kind =
    case kind of
        One ->
            "one"

        Two n ->
            String.fromInt n
|]


wildcardModule :: T.Text
wildcardModule = [text|
module Wildcard exposing (toText)

import Kinds


toText : Kinds.Kind -> String
toText kind =
    case kind of
        Kinds.One ->
            "one"

        _ ->
            "more"
|]


signatureModule :: T.Text
signatureModule = [text|
module Signature exposing (same, size)

import Kinds


same : Kinds.Kind -> Kinds.Kind
same kind =
    kind


size : Kinds.Size -> String
size n =
    String.fromInt n
|]


helpersModule :: T.Text
helpersModule = [text|
module Helpers exposing (..)


helper : String -> String
helper s =
    s ++ "!"


unused : Int
unused =
    1
|]


moreHelpersModule :: T.Text
moreHelpersModule = [text|
module MoreHelpers exposing (more)


more : String -> String
more s =
    s ++ s
|]


openModule :: T.Text
openModule = [text|
module Open exposing (text)

import Helpers exposing (..)


text : String
text =
    helper "open"
|]


qualifiedModule :: T.Text
qualifiedModule = [text|
module Qualified exposing (text)

import Helpers


text : String
text =
    Helpers.helper "qualified"
|]


prefixModule :: T.Text
prefixModule = [text|
module Prefix exposing (text)

import Helpers as H
import MoreHelpers as H


text : String
text =
    H.more (H.helper "prefix")
|]


second :: T.Text
second = [text|
module Second exposing (body)

import Texts


body : String
body =
    Texts.english.body ++ "!"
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

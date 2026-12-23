{-# LANGUAGE OverloadedStrings #-}

module Test.Caching where

import qualified Data.List as List
import qualified System.Directory as Dir
import System.FilePath ((</>), takeFileName)

import EasyTest

import Test.ElmHome (seedElmHome)
import Test.Helpers
import Lamdera hiding ((&))

import Lamdera.Compile
import qualified Lamdera.Version


all = EasyTest.run suite


{-| Elm and Lamdera share ELM_HOME. Elm's artifacts of a package (`artifacts.dat`) have no
wire codecs, so Lamdera must not read them, nor write over them (Lamdera.Version.artifacts).
-}
suite :: Test ()
suite = tests
  [ scope "a package compiled with Elm first will gracefully recompile with Lamdera" $
      withProjectCopy "test/scenario-empty-elm-init" $ \project -> do
        let
          elmHome = project </> "elm-home"
          byElm = "compiled by Elm"
          make = withElmHome elmHome $ captureProcessOutput $ Lamdera.Compile.makeDev project ["src/Main.elm"]

        first <- io $ seedElmHome project elmHome >> make
        scope "with no artifacts" $ expectTextContains first "Success!"

        -- As if Elm had built these packages, and Lamdera never had
        ours <- io $ filter ((==) Lamdera.Version.artifacts . takeFileName) <$> filesIn elmHome
        let elms = fmap (\file -> dropEnd (length Lamdera.Version.artifacts) file <> "artifacts.dat") ours
        io $ do
          mapM_ Dir.removeFile ours
          mapM_ (\file -> writeUtf8 file byElm) elms
          rmdir $ project </> "elm-stuff"

        -- Uses a wire codec, which Elm's artifacts wouldn't have
        io $ writeUtf8 (project </> "src/Main.elm") $
          "module Main exposing (main, will_fail_on_elm_caches)\n\nimport Html\n\n\nmain =\n    Html.text \"hello!\"\n\n\nwill_fail_on_elm_caches =\n    Html.w3_encode_Html\n"
        second <- io make

        scope "with Elm's artifacts" $ expectTextContains second "Success!"
        scope "every package was built again" $ do
          expect (not (null ours))
          again <- io $ mapM Dir.doesFileExist ours
          expect (and again)
        scope "Elm's artifacts are left as they were" $ do
          contents <- io $ mapM readUtf8Text elms
          expectEqual (List.nub contents) [Just byElm]
  ]


dropEnd :: Int -> [a] -> [a]
dropEnd n xs =
  take (length xs - n) xs


filesIn :: FilePath -> IO [FilePath]
filesIn dir = do
  entries <- Dir.listDirectory dir
  concat <$> mapM
    (\entry -> do
      let path = dir </> entry
      isDir <- Dir.doesDirectoryExist path
      if isDir then filesIn path else pure [path]
    )
    entries

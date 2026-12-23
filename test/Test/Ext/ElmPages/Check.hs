{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE BangPatterns #-}

module Test.Ext.ElmPages.Check where

import qualified Data.Text as T

import EasyTest
import Test.Helpers
import qualified System.Directory as Dir

import Ext.Common
import Lamdera hiding (atomicPutStrLn)
import Lamdera.Compile
import qualified Lamdera.Relative

all = EasyTest.run suite


suite :: Test ()
suite = tests $
  [ scope "isWireCompatible" $ requireBinaryOnPath "npm" $ requireBinaryOnPath "lamdera" $ do
      -- The elm-pages it runs is the one it installs here, at the commit below
      p <- io $ Lamdera.Relative.requireDir "test/scenario-elm-pages-incompatible-wire"
      actual <- io $ do

        atomicPutStrLn $ "project dir is" <> p

        Dir.withCurrentDirectory p $ do
          elmPagesExists <- Dir.doesDirectoryExist "elm-pages"
          if not elmPagesExists
            then do
              bash $ "git clone https://github.com/dillonkearns/elm-pages.git elm-pages"
              bash $ "cd elm-pages && git checkout f4c50f9310348d4943cff2960892b65dc8081900"
            else pure ""
          bash $ "npm i --legacy-peer-deps"
          bash $ "npm run build"

      expectTextContains (stringToText actual) "Route.Index.Data.unserialisableValue must not contain functions"
  ]

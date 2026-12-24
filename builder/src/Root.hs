{-# LANGUAGE BangPatterns, EmptyDataDecls #-}
module Root
  ( Root
  , pwd
  , findRoot
  , findRootHelp -- @LAMDERA
  , toFilePath -- @LAMDERA
  , fromFilePath -- @LAMDERA
  , stuffToFilePath -- @LAMDERA
  , getElmHomePath -- @LAMDERA
  --
  , Stuff
  , getStuff
  --
  , elm_json
  , src
  , readme
  , license
  --
  , details
  , interfaces
  , objects
  , elmi
  , elmo
  , elmu -- @LAMDERA
  , unfinished -- @LAMDERA
  --
  , Path(..)
  , toAbsolutePath
  , toRelativePath
  , toOriginalPath
  --
  , PROJECT
  , withRootLock
  , PACKAGES
  , withRegistryLock
  --
  , PackageCache
  , getPackageCache
  , registry
  , package
  , packageRoot
  --
  , getReplCache
  , getReplTmpRoot
  --
  , prepublishDir
  --
  , ElmHome(..)
  , getElmHome
  )
  where


import qualified System.Directory as Dir
import qualified System.Environment as Env
import qualified System.FileLock as Lock
import qualified System.FilePath as FP
import System.FilePath ((</>), (<.>))

import qualified File

import qualified AST.Prim.Module as Module
import qualified Elm.Package as Pkg
import qualified Elm.Version as V


import Lamdera ((&))
import qualified Lamdera
import qualified Lamdera.Version


-- ROOT


newtype Root = Root FilePath


pwd :: IO Root
pwd =
  Root <$> Dir.getCurrentDirectory


findRoot :: IO (Maybe Root)
findRoot =
  do  dir <- Dir.getCurrentDirectory
      findRootHelp (FP.splitDirectories dir)


findRootHelp :: [String] -> IO (Maybe Root)
findRootHelp dirs =
  case dirs of
    [] ->
      return Nothing

    _:_ ->
      do  exists <- Dir.doesFileExist (FP.joinPath dirs </> "elm.json")
          if exists
            then return $ Just $ Root $ FP.joinPath dirs
            else findRootHelp (init dirs)



-- STUFF


newtype Stuff = Stuff FilePath


getStuff :: Root -> IO Stuff
getStuff (Root root) =
  do  let dir = root </> "elm-stuff" </> V.toChars V.compiler
                  & Lamdera.alternativeImplementation (root </> "elm-stuff" </> Lamdera.Version.medium)
      Dir.createDirectoryIfMissing True dir
      return (Stuff dir)



-- PATHS


elm_json :: Root -> FilePath
src      :: Root -> FilePath
readme   :: Root -> FilePath
license  :: Root -> FilePath

elm_json (Root root) = root </> "elm.json"
src      (Root root) = root </> "src"
readme   (Root root) = root </> "README.md"
license  (Root root) = root </> "LICENSE"


details    :: Stuff -> FilePath
interfaces :: Stuff -> FilePath
objects    :: Stuff -> FilePath

details    (Stuff stuff) = stuff </> "d.dat"
interfaces (Stuff stuff) = stuff </> "i.dat"
objects    (Stuff stuff) = stuff </> "o.dat"


-- @LAMDERA there while a build is writing, see UNFINISHED BUILDS in Elm.Details
unfinished :: Stuff -> FilePath
unfinished (Stuff stuff) = stuff </> "unfinished"


elmi :: Stuff -> Module.Name -> FilePath
elmo :: Stuff -> Module.Name -> FilePath
elmu :: Stuff -> Module.Name -> FilePath -- @LAMDERA what the module uses of the others, see Elm.Uses

elmi (Stuff stuff) name = stuff </> Module.toDashPath name <.> "elmi"
elmo (Stuff stuff) name = stuff </> Module.toDashPath name <.> "elmo"
elmu (Stuff stuff) name = stuff </> Module.toDashPath name <.> "elmu"



-- PATH


data Path
  = Absolute FilePath
  | Relative FilePath
  deriving (Eq)


toAbsolutePath :: Root -> Path -> FilePath
toAbsolutePath (Root root) path =
  case path of
    Absolute dir -> dir
    Relative dir -> root </> dir


toRelativePath :: Root -> FilePath -> FilePath
toRelativePath (Root root) path =
  FP.makeRelative root path


toOriginalPath :: Path -> FilePath
toOriginalPath path =
  case path of
    Absolute dir -> dir
    Relative dir -> dir



-- LOCK


data PROJECT


withRootLock :: Root -> (File.Writer t -> Stuff -> IO a) -> IO a
withRootLock root callback =
  File.withWriter $ \writer ->
    do  stuff@(Stuff dir) <- getStuff root
        Lock.withFileLock (dir </> "lock") Lock.Exclusive (\_ -> callback writer stuff)
          & Lamdera.alternativeImplementation (do
              Lamdera.debug "🔒 withRootLock"
              !res <- Lock.withFileLock (dir </> "lock") Lock.Exclusive (\_ -> callback writer stuff)
              Lamdera.debug "🔓 unlocking withRootLock"
              pure res
            )



-- REGISTRY LOCK
--
-- PERF since many artifacts are guaranteed to be the same every time, maybe try
-- to find a way to write temporary files and then move them into place. If two
-- processes overwrite each other that should be okay.


data PACKAGES


withRegistryLock :: PackageCache -> (File.Writer PACKAGES -> IO a) -> IO a
withRegistryLock (PackageCache dir) callback =
  File.withWriter $ \writer ->
    Lock.withFileLock (dir </> "lock") Lock.Exclusive (\_ -> callback writer)



-- PACKAGE CACHES


newtype PackageCache = PackageCache FilePath


getPackageCache :: IO PackageCache
getPackageCache =
  PackageCache <$> getCacheDir "packages"


registry :: PackageCache -> FilePath
registry (PackageCache dir) =
  dir </> "registry.dat"


package :: PackageCache -> Pkg.Name -> V.Version -> FilePath
package (PackageCache dir) name version =
  dir </> Pkg.toFilePath name </> V.toChars version


packageRoot :: PackageCache -> Pkg.Name -> V.Version -> Root
packageRoot c p v =
  Root (package c p v)



-- CACHE


getReplCache :: IO FilePath
getReplCache =
  getCacheDir "repl"


getReplTmpRoot :: IO Root
getReplTmpRoot =
  do  dir <- getCacheDir "repl"
      return $ Root (dir </> "tmp")


getCacheDir :: FilePath -> IO FilePath
getCacheDir projectName =
  do  (ElmHome home) <- getElmHome
      let root = home </> V.toChars V.compiler </> projectName
      Dir.createDirectoryIfMissing True root
      return root



-- PUBLISH


prepublishDir :: Root -> (Root, FilePath)
prepublishDir (Root root) =
    (Root dir, dir)
  where
    dir = root </> "prepublish"



-- ELM HOME


newtype ElmHome =
  ElmHome FilePath


getElmHome :: IO ElmHome
getElmHome =
  do  maybeCustomHome <- Env.lookupEnv "ELM_HOME"
      case maybeCustomHome of
        Just customHome -> return $ ElmHome customHome
        Nothing -> ElmHome <$> Dir.getAppUserDataDirectory "elm"
          -- & Lamdera.alternativeImplementation (Dir.getAppUserDataDirectory "lamdera")



-- @LAMDERA
--
-- Lamdera's own code (extra/, ext-*/) works with plain FilePaths for project roots.


toFilePath :: Root -> FilePath
toFilePath (Root root) =
  root


fromFilePath :: FilePath -> Root
fromFilePath =
  Root


stuffToFilePath :: Stuff -> FilePath
stuffToFilePath (Stuff dir) =
  dir


getElmHomePath :: IO FilePath
getElmHomePath =
  do  (ElmHome home) <- getElmHome
      return home

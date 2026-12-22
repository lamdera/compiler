module ProjectInterfaces
  ( Interfaces
  , new
  , load
  , loadPrints
  , add
  )
  where


import Data.IORef (IORef, atomicModifyIORef', newIORef)
import qualified Data.ByteString as B
import qualified Data.Map as Map
import System.IO.Unsafe (unsafeInterleaveIO, unsafePerformIO)

import qualified AST.Prim.Module as Module
import qualified AST.Prim.TypeName as T
import qualified Elm.Interface as I
import qualified Elm.ModuleName as ModuleName
import qualified Elm.Uses as Uses
import qualified Ext.MemoryCache as MemoryCache
import qualified File
import qualified Root as R


{-| @LAMDERA The interfaces of a project's modules during one build.

An .elmi has the aliases of the project by name (PROJECT ALIASES in Elm.Interface), and
the body of an alias is in the interface of the module that declares it. So interfaces
are read through here, where each one is decoded at most once per build, and an alias
found in one leads to the body in the other when something looks at it.

The body of an alias is one value in memory, however many interfaces mention it.

It lasts one build because an interface has the bodies of aliases of other modules in it,
as they are in this build.
-}
data Interfaces =
  Interfaces R.Stuff (IORef (Map.Map Module.Name Entry))


-- Lazy: made when something first asks for the module, evaluated outside of the IORef.
data Entry =
  Entry
    { _iface  :: Maybe I.Interface
    , _prints :: Maybe Uses.Prints
    }


new :: R.Stuff -> IO Interfaces
new stuff =
  Interfaces stuff <$> newIORef Map.empty


{-| The interface of a module that did not compile in this build, or that did and was
added. Nothing when its file is missing or corrupt.
-}
load :: Interfaces -> Module.Name -> IO (Maybe I.Interface)
load ifaces name =
  do  entry <- getEntry ifaces name
      return $! _iface entry


loadPrints :: Interfaces -> Module.Name -> IO (Maybe Uses.Prints)
loadPrints ifaces name =
  do  entry <- getEntry ifaces name
      return $! _prints entry


{-| The interface of a module that just compiled, from its bytes. What comes out of the
type checker has a copy of its own of many types, and this way it can go. It has to be
added before any module that imports it compiles.
-}
add :: Interfaces -> Module.Name -> B.ByteString -> IO (Maybe I.Interface)
add ifaces@(Interfaces _ ref) name bytes =
  do  entry <- toEntry ifaces name (return (Just bytes))
      atomicModifyIORef' ref $ \dict -> (Map.insert name entry dict, ())
      return $! _iface entry


getEntry :: Interfaces -> Module.Name -> IO Entry
getEntry ifaces@(Interfaces stuff ref) name =
  do  entry <- toEntry ifaces name (MemoryCache.readElmiFor stuff name)
      atomicModifyIORef' ref $ \dict ->
        case Map.lookup name dict of
          Just known -> (dict, known)
          Nothing    -> (Map.insert name entry dict, entry)


toEntry :: Interfaces -> Module.Name -> IO (Maybe B.ByteString) -> IO Entry
toEntry ifaces@(Interfaces stuff _) name getBytes =
  do  iface <- unsafeInterleaveIO $
        do  maybeBytes <- getBytes
            case maybeBytes of
              Nothing    -> return Nothing
              Just bytes -> File.decodeRaw (I.dProjectInterface (findAlias ifaces)) (R.elmi stuff name) bytes
      return $ Entry iface (fmap Uses.prints iface)


{-| Everything a module mentions is declared in modules it imports, directly or not, so by
the time it is looked at they have compiled. An interface that is missing even so means
that elm-stuff was changed by hand.
-}
findAlias :: Interfaces -> ModuleName.Canonical -> T.Name -> I.Aliased
findAlias ifaces (ModuleName.Canonical _ name) aliasName =
  unsafePerformIO $
    do  maybeIface <- load ifaces name
        case Map.lookup aliasName . I._types =<< maybeIface of
          Just decl -> return $ I.extract (const missing) (\(I.Alias _ _ aliased) -> aliased) decl
          Nothing   -> return missing
  where
    missing =
      error $
        "Cannot find the type alias " ++ T.nameToChars aliasName ++ " in the cached interface of "
        ++ Module.toChars name ++ ". Delete elm-stuff and try again."

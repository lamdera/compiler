{-# LANGUAGE BangPatterns, TemplateHaskell #-}
module Generate
  ( debug
  , dev
  , prod
  , repl
  )
  where


import Prelude hiding (cycle, print)
import Control.Concurrent (readMVar)
import Control.Monad (liftM2, void, when)
import qualified Data.ByteString.Builder as B
import qualified Data.Map as Map
import qualified Data.Map.Utils as Map
import qualified Data.Maybe as Maybe
import qualified Data.Set as Set -- @LAMDERA
import qualified Data.NonEmptyList as NE

import qualified ThreadSafe.Fork as Fork

import qualified AST.Optimized as Opt
import qualified AST.Prim.Module as Module
import qualified AST.Prim.Name as N
import qualified Build
import qualified Elm.Compiler.Type.Extract as Extract
import qualified Elm.Details as Details
import qualified Elm.Interface as I
import qualified Elm.ModuleName as ModuleName
import qualified Elm.Package as Pkg
import qualified File
import qualified Generate.JavaScript as JS
import qualified Generate.Mode as Mode
import qualified Nitpick.Debug as Nitpick
import qualified ProjectInterfaces -- @LAMDERA
import qualified Reporting.Exit as Exit
import qualified Reporting.Task as Task
import qualified Root as R


import Lamdera ((&))
import qualified Lamdera
import qualified Lamdera.AppConfig
import qualified Lamdera.CompileMeta -- @LAMDERA checkForLamderaCodecs
import qualified Lamdera.WireSchema -- @LAMDERA
import qualified Ext.MemoryCache as MemoryCache -- @LAMDERA the lamdera live session
import Data.Dynamic (fromDynamic, toDyn) -- @LAMDERA
import Control.Exception (evaluate) -- @LAMDERA

-- NOTE: This is used by Make, Repl, and Reactor right now. But it may be
-- desireable to have Repl and Reactor to keep foreign objects in memory
-- to make things a bit faster?



-- GENERATORS


type Task a =
  Task.Task Exit.Generate a


debug :: R.Stuff -> Details.Details -> Build.Artifacts -> Task B.Builder
debug stuff details (Build.Artifacts pkg ifaces roots modules) =
  do  loading <- loadObjects stuff details modules
      types   <- loadTypes ifaces modules
      objects <- finalizeObjects loading
      let mode = Mode.Dev (Just types)
      let graph_ = objectsToGlobalGraph objects
      graph <- Task.io $ Lamdera.AppConfig.injectConfig graph_
      let mains = gatherMains pkg objects roots
      checkForLamderaCodecs graph mains -- @LAMDERA
      Task.io $ Lamdera.WireSchema.writeForGraph pkg graph -- @LAMDERA elm-stuff/lamdera/.lamdera-wire-schema.json
      esmEnabled <- Task.io $ Lamdera.useEsm
      return $ JS.generate mode graph mains
        & Lamdera.alternativeImplementationWhen esmEnabled
            (JS.generateEsm mode graph mains)


dev :: R.Stuff -> Details.Details -> Build.Artifacts -> Task B.Builder
dev stuff details (Build.Artifacts pkg _ roots modules) =
  do  objects <- finalizeObjects =<< loadObjects stuff details modules
      let mode = Mode.Dev Nothing
      let graph_ = objectsToGlobalGraph objects
      graph <- Task.io $ Lamdera.AppConfig.injectConfig graph_
      let mains = gatherMains pkg objects roots
      checkForLamderaCodecs graph mains -- @LAMDERA
      esmEnabled <- Task.io $ Lamdera.useEsm
      -- @LAMDERA with a `lamdera live` session (either backing) reuse the JS of definitions that did not change
      memory <- Task.io $ MemoryCache.forStuff stuff
      let js = JS.generate mode graph mains
                 & Lamdera.alternativeImplementationWhen esmEnabled
                     (JS.generateEsm mode graph mains)
      -- @LAMDERA without one, another core starts on the JS now
      Task.io $ when (Maybe.isNothing memory) $ void $ evaluate js
      Task.io $ Lamdera.WireSchema.writeForGraph pkg graph -- @LAMDERA elm-stuff/lamdera/.lamdera-wire-schema.json
      case memory of
        Just store | not esmEnabled ->
          Task.io $
          do  kept <- MemoryCache.getJsCache store
              let (jsCached, cache) = JS.generateCached (maybe JS.emptyJsCache id (fromDynamic =<< kept)) mode graph mains
              -- walk the graph now, so the kept cache does not hold on to the whole traversal state
              _ <- evaluate cache
              MemoryCache.setJsCache store (toDyn cache)
              -- (evaluated first, or the Dynamic would hold on to the whole cache)
              listing <- evaluate (JS.jsCacheListing cache)
              _ <- MemoryCache.recordJsBuild store (toDyn listing) -- for Lamdera.HotPatch
              return jsCached

        _ ->
          return js


prod :: R.Stuff -> Details.Details -> Build.Artifacts -> Task B.Builder
prod stuff details (Build.Artifacts pkg _ roots modules) =
  do  objects <- finalizeObjects =<< loadObjects stuff details modules
      checkForDebugUses objects
      let graph_ = objectsToGlobalGraph objects
      graph <- Task.io $ Lamdera.AppConfig.injectConfig graph_
      longNamesEnabled <- Task.io $ Lamdera.useLongNames
      let mode = Mode.Prod (Mode.shortenFieldNames graph)
                   & Lamdera.alternativeImplementationWhen longNamesEnabled
                       (Mode.Prod (Mode.legibleFieldNames graph))
      let mains = gatherMains pkg objects roots
      checkForLamderaCodecs graph mains -- @LAMDERA
      esmEnabled <- Task.io $ Lamdera.useEsm
      js <- Task.io $ evaluate $ -- @LAMDERA (another core starts on it now)
        JS.generate mode graph mains
          & Lamdera.alternativeImplementationWhen esmEnabled
              (JS.generateEsm mode graph mains)
      Task.io $ Lamdera.WireSchema.writeForGraph pkg graph -- @LAMDERA elm-stuff/lamdera/.lamdera-wire-schema.json
      return js


repl :: R.Stuff -> Details.Details -> Bool -> Build.ReplArtifacts -> N.Name -> Task B.Builder
repl stuff details ansi (Build.ReplArtifacts home modules localizer annotations) name =
  do  objects <- finalizeObjects =<< loadObjects stuff details modules
      let graph_ = objectsToGlobalGraph objects
      graph <- Task.io $ Lamdera.AppConfig.injectConfig graph_
      return $ JS.genForRepl ansi localizer graph home name $
        $(Map.require 'repl) name annotations N.toChars



-- CHECK FOR DEBUG


checkForDebugUses :: Objects -> Task ()
checkForDebugUses (Objects _ locals) =
  case Map.keys (Map.filter Nitpick.hasDebugUses locals) of
    []   -> return ()
    m:ms -> Task.throw (Exit.GenerateCannotOptimizeDebugValues m ms)



-- @LAMDERA CHECK FOR LAMDERA CODECS


{-| Bytes in a port or in flags is a Lamdera addition, converted at the boundary by
helpers in lamdera/codecs (see Optimize.Port). Lamdera apps always have that package
through lamdera/core, but other projects compiled with lamdera might not, and code
generation then crashed on the missing definition (lamdera/compiler#26, #59).
Only what main reaches counts, as code generation drops the rest.
-}
checkForLamderaCodecs :: Opt.GlobalGraph -> Map.Map ModuleName.Canonical Opt.Main -> Task ()
checkForLamderaCodecs graph mains =
  let
    nodes = Opt._g_nodes graph

    missing =
      Set.fromList
        [ Opt.Global ModuleName.lamderaWire3 (N.fromChars "encodeBytes_")
        , Opt.Global ModuleName.lamderaWire3 (N.fromChars "decodeBytes_")
        ]
        & Set.filter (\global -> Map.notMember global nodes)

    reach seen worklist =
      case worklist of
        [] -> seen
        global : rest
          | Set.member global seen -> reach seen rest
          | otherwise ->
              reach (Set.insert global seen)
                (Set.toList (Lamdera.CompileMeta.nodeDeps (Map.lookup global nodes)) ++ rest)

    needingCodecs =
      reach Set.empty (fmap (\home -> Opt.Global home N.main) (Map.keys mains))
        & Set.toList
        & Maybe.mapMaybe (\global ->
            case Map.lookup global nodes of
              Just node
                | not (Set.disjoint missing (Lamdera.CompileMeta.nodeDeps (Just node))) ->
                    Just (describe global node)
              _ ->
                Nothing
          )

    describe (Opt.Global (ModuleName.Canonical _ home) name) node =
      case node of
        Opt.PortIncoming _ _ -> "port `" <> N.toChars name <> "` in " <> Module.toChars home
        Opt.PortOutgoing _ _ -> "port `" <> N.toChars name <> "` in " <> Module.toChars home
        _ | name == N.main -> "the flags of `main` in " <> Module.toChars home
        _ -> Module.toChars home <> "." <> N.toChars name
  in
  if Set.null missing || null needingCodecs
    then return ()
    else Task.throw (Exit.GenerateMissingLamderaCodecs needingCodecs)



-- GATHER MAINS


gatherMains :: Pkg.Name -> Objects -> NE.List Build.Root -> Map.Map ModuleName.Canonical Opt.Main
gatherMains pkg (Objects _ locals) roots =
  Map.fromList $ Maybe.mapMaybe (lookupMain pkg locals) (NE.toList roots)


lookupMain :: Pkg.Name -> Map.Map Module.Name Opt.LocalGraph -> Build.Root -> Maybe (ModuleName.Canonical, Opt.Main)
lookupMain pkg locals root =
  let
    toPair name (Opt.LocalGraph maybeMain _ _) =
      (,) (ModuleName.Canonical pkg name) <$> maybeMain
  in
  case root of
    Build.Inside  name     -> toPair name =<< Map.lookup name locals
    Build.Outside name _ g -> toPair name g



-- LOADING OBJECTS


data LoadingObjects =
  LoadingObjects
    { _foreign_mvar :: Fork.SafeMVar (Maybe Opt.GlobalGraph)
    , _local_mvars :: Map.Map Module.Name (Fork.SafeMVar (Maybe Opt.LocalGraph))
    }


loadObjects :: R.Stuff -> Details.Details -> [Build.Module] -> Task LoadingObjects
loadObjects stuff details modules =
  Task.io $
  do  mvar <- Details.loadObjects stuff details
      mvars <- traverse (loadObject stuff) modules
      return $ LoadingObjects mvar (Map.fromList mvars)


loadObject :: R.Stuff -> Build.Module -> IO (Module.Name, Fork.SafeMVar (Maybe Opt.LocalGraph))
loadObject stuff modul =
  case modul of
    Build.Fresh  name _ graph -> (,) name <$> Fork.cached (Just graph)
    Build.Cached name _ _     -> (,) name <$> Fork.fork name (MemoryCache.readElmoFor stuff name) -- @LAMDERA was File.readBytes Opt.dLocalGraph (R.elmo stuff name)



-- FINALIZE OBJECTS


data Objects =
  Objects
    { _foreign :: Opt.GlobalGraph
    , _locals :: Map.Map Module.Name Opt.LocalGraph
    }


finalizeObjects :: LoadingObjects -> Task Objects
finalizeObjects (LoadingObjects mvar mvars) =
  Task.eio id $
  do  result  <- Fork.await mvar
      results <- traverse Fork.await mvars
      case liftM2 Objects result (sequence results) of
        Just loaded -> return (Right loaded)
        Nothing     -> return (Left Exit.GenerateCannotLoadArtifacts)


objectsToGlobalGraph :: Objects -> Opt.GlobalGraph
objectsToGlobalGraph (Objects globals locals) =
  foldr Opt.addLocalGraph globals locals



-- LOAD TYPES


loadTypes :: Map.Map ModuleName.Canonical I.DependencyInterface -> [Build.Module] -> Task Extract.Types
loadTypes ifaces modules =
  Task.eio id $
  do  mvars <- traverse loadTypesHelp modules
      let !foreigns = Extract.mergeMany (Map.elems (Map.mapWithKey Extract.fromDependencyInterface ifaces))
      results <- traverse Fork.await mvars
      case sequence results of
        Just ts -> return (Right (Extract.merge foreigns (Extract.mergeMany ts)))
        Nothing -> return (Left Exit.GenerateCannotLoadArtifacts)


loadTypesHelp :: Build.Module -> IO (Fork.SafeMVar (Maybe Extract.Types))
loadTypesHelp modul =
  case modul of
    Build.Fresh name iface _ ->
      Fork.cached $ Just $ Extract.fromInterface name iface

    Build.Cached name _ ciMVar ->
      do  cachedInterface <- readMVar ciMVar
          case cachedInterface of
            Build.Unneeded projectIfaces ->
              Fork.fork name $
                do  maybeIface <- ProjectInterfaces.load projectIfaces name -- @LAMDERA was File.readBytes I.dInterface (R.elmi stuff name)
                    return $ Extract.fromInterface name <$> maybeIface

            Build.Loaded iface ->
              Fork.cached $ Just (Extract.fromInterface name iface)

            Build.Corrupted ->
              Fork.cached Nothing

{- MANUALLY FORMATTED -}
module Builder.Generate exposing
  ( debug
  , dev
  , prod
  , repl
  --
  , GlobalState
  , LocalState
  , initialState
  )


import Builder.Build as Build
import Builder.Elm.CompilerArtifacts as CompilerArtifacts
import Builder.Elm.Details as Details
import Builder.Elm.Outline as Outline
import Builder.File as File
import Builder.Reporting.Exit as Exit
import Builder.Reporting.Task as Task
import Builder.Stuff as Stuff
import Compiler.AST.Optimized as Opt
import Compiler.Data.Name as N
import Compiler.Data.NonEmptyList as NE
import Compiler.Elm.Compiler.Type.Extract as Extract
import Compiler.Elm.Interface as I
import Compiler.Elm.ModuleName as ModuleName
import Compiler.Elm.Package as Pkg
import Compiler.Generate.JavaScript as JS
import Compiler.Generate.Mode as Mode
import Compiler.Lamdera.Injections as Injections
import Compiler.Nitpick.Debug as Nitpick
import Extra.Data.Binary as B
import Extra.Data.Binary.Put as BP
import Extra.System.Dir as Dir exposing (FilePath)
import Extra.System.MVar exposing (MVar)
import Extra.Type.Either exposing (Either(..))
import Extra.Type.Lens exposing (Lens)
import Extra.Type.List as MList exposing (TList)
import Extra.Type.Map as Map
import Extra.Type.Maybe as MMaybe
import Extra.Type.Set as Set
import Extra.System.IO as IO
import Extra.System.MVar as MVar
import Global


-- NOTE: This is used by Make, Repl, and Reactor right now. But it may be
-- desireable to have Repl and Reactor to keep foreign objects in memory
-- to make things a bit faster?



-- PUBLIC STATE


type alias GlobalState f g h =
  Build.GlobalState (LocalState f g h) f g h

type LocalState f g h = LocalState
  {- mvLocalGraph -} (MVar.State (GlobalState f g h) (Maybe Opt.LocalGraph))
  {- mvTypes -} (MVar.State (GlobalState f g h) (Maybe Extract.Types))
  {- cache -} (File.BinCache Opt.LocalGraph)


initialState : LocalState f g h
initialState = LocalState
  {- mvLocalGraph -} (MVar.initialState "LocalGraph")
  {- mvTypes -} (MVar.initialState "Types")
  {- caches -} File.emptyCache


lensMVLocalGraph : Lens (GlobalState f g h) (MVar.State (GlobalState f g h) (Maybe Opt.LocalGraph))
lensMVLocalGraph =
  { getter = \(Global.State _ _ _ _ (LocalState x _ _) _ _ _) -> x
  , setter = \x (Global.State a b c d (LocalState _ bi ci) f g h) -> Global.State a b c d (LocalState x bi ci) f g h
  }

lensMVTypes : Lens (GlobalState f g h) (MVar.State (GlobalState f g h) (Maybe Extract.Types))
lensMVTypes =
  { getter = \(Global.State _ _ _ _ (LocalState _ x _) _ _ _) -> x
  , setter = \x (Global.State a b c d (LocalState ai _ ci) f g h) -> Global.State a b c d (LocalState ai x ci) f g h
  }

lensLocalGraphCache : Lens (GlobalState f g h) (File.BinCache Opt.LocalGraph)
lensLocalGraphCache =
  { getter = \(Global.State _ _ _ _ (LocalState _ _ x) _ _ _) -> x
  , setter = \x (Global.State a b c d (LocalState ai bi _) f g h) -> Global.State a b c d (LocalState ai bi x) f g h
  }



-- PRIVATE IO


type alias IO f g h v =
  IO.IO (GlobalState f g h) v



-- GENERATORS


type alias Task z f g h v =
  Task.Task z (GlobalState f g h) Exit.Generate v


debug : FilePath -> Details.Details -> Build.Artifacts -> Task z f g h String
debug root details (Build.Artifacts pkg ifaces roots modules) =
  Task.bind (loadObjects root details modules) <| \loading ->
  Task.bind (loadTypes root ifaces modules) <| \types ->
  Task.bind (finalizeObjects loading) <| \objects ->
  let mode = Mode.Dev (Just types) in
  let graph = objectsToGlobalGraph objects in
  let mains = gatherMains pkg objects roots in
  Task.return <| JS.generate mode graph mains


dev : FilePath -> Details.Details -> Build.Artifacts -> Task z f g h String
dev root details (Build.Artifacts pkg _ roots modules) =
  Task.bind (Task.andThen finalizeObjects <| loadObjects root details modules) <| \objects ->
  let mode = Mode.Dev Nothing in
  let graph = objectsToGlobalGraph objects in
  let mains = gatherMains pkg objects roots in
  Task.return <| JS.generate mode graph mains


prod : FilePath -> Details.Details -> Build.Artifacts -> Task z f g h String
prod root details (Build.Artifacts pkg _ roots modules) =
  Task.bind (Task.andThen finalizeObjects <| loadObjects root details modules) <| \objects ->
  Task.bind (checkForDebugUses objects) <| \_ ->
  let graph = objectsToGlobalGraph objects in
  let mode = Mode.Prod (Mode.shortenFieldNames graph) in
  let mains = gatherMains pkg objects roots in
  Task.return <| JS.generate mode graph mains


repl : FilePath -> Details.Details -> Bool -> Set.Set N.Name -> Build.ReplArtifacts -> N.Name -> Task z f g h String
repl root details ansi captures (Build.ReplArtifacts home modules localizer annotations) name =
  Task.bind (Task.andThen finalizeObjects <| loadObjects root details modules) <| \objects ->
  Task.bind (Task.io (addWireCodecs root details home name (objectsToGlobalGraph objects))) <| \graph -> -- @LAMDERA
  Task.return <| JS.generateForRepl ansi captures localizer graph home name (Map.ex annotations name)


-- @LAMDERA WIRE CODECS


{-| The compiler generates w3_encode_T, w3_decode_T and w3_unsafe_decode_T, which are only
stubs in what this worker compiled (see Compiler.Lamdera.Injections). For each module whose
codecs the value to print depends on, replace them with those in the .elmo `lamdera live`
wrote, and again for the codecs those depend on.

The stubs stay, and say so when called, if the .elmo is missing or older than the module's
source: its codecs could be those of other types.
-}
addWireCodecs : FilePath -> Details.Details -> ModuleName.Canonical -> N.Name -> Opt.GlobalGraph -> IO f g h Opt.GlobalGraph
addWireCodecs root details home name graph =
  addWireCodecsHelp root details (Opt.toGlobalComparable (Opt.Global home name)) Set.empty graph


addWireCodecsHelp : FilePath -> Details.Details -> Opt.GlobalComparable -> Set.Set ModuleName.Raw -> Opt.GlobalGraph -> IO f g h Opt.GlobalGraph
addWireCodecsHelp root details start done ((Opt.GlobalGraph nodes _) as graph) =
  let
    wireModule ( ( modul, pkg ), name ) =
      if pkg == Pkg.toComparable Pkg.dummyName && Injections.isWireFunction name && not (Set.member modul done)
        then Just modul
        else Nothing
  in
  case Set.toList (Set.fromList (MList.mapMaybe wireModule (Set.toList (reachable nodes [ start ] Set.empty)))) of
    [] ->
      IO.return graph

    moduls ->
      IO.bind (MList.foldlM IO.return IO.bind (addWireCodecsOf root details) graph moduls) <| \newGraph ->
      addWireCodecsHelp root details start (Set.union done (Set.fromList moduls)) newGraph


addWireCodecsOf : FilePath -> Details.Details -> Opt.GlobalGraph -> ModuleName.Raw -> IO f g h Opt.GlobalGraph
addWireCodecsOf root details ((Opt.GlobalGraph nodes fields) as graph) modul =
  let elmo = Details.compilerElmo root modul in
  IO.bind (File.getTime elmo) <| \elmoTime ->
  IO.bind (sourceTime root details modul) <| \time ->
  if File.toMillis elmoTime < time then
    IO.return graph
  else
    IO.bind (File.readBinaryCache lensLocalGraphCache bCompilerLocalGraph elmo) <| \maybeCompiled ->
    case maybeCompiled of
      Nothing ->
        IO.return graph

      Just (Opt.LocalGraph _ compiled _) ->
        let
          codecs = Map.mapMaybeWithKey (\( _, name ) node -> if Injections.isWireFunction name then Just node else Nothing) compiled
        in
        -- the rest of the .elmo only where this worker has nothing: codecs that depend on
        -- each other are one node, with a name of its own
        IO.return <| Opt.GlobalGraph (Map.union codecs (Map.union nodes compiled)) fields


{-| When a module's source last changed, 0 if it is not there -}
sourceTime : FilePath -> Details.Details -> ModuleName.Raw -> IO f g h Int
sourceTime root (Details.Details _ outline _ _ _ _) modul =
  let
    toTime srcDir =
      let
        dir =
          case srcDir of
            Outline.AbsoluteSrcDir absolute -> absolute
            Outline.RelativeSrcDir relative -> Dir.combine root relative
      in
      IO.fmap File.toMillis <| File.getTime <|
        Dir.addExtension (Dir.addNames dir (ModuleName.toFileNames modul)) "elm"
  in
  case outline of
    Details.ValidPkg _ _ _ ->
      IO.return 0

    Details.ValidApp srcDirs ->
      IO.fmap (MList.foldl max 0) <|
        MList.traverse IO.pure IO.liftA2 toTime (NE.toList srcDirs)


reachable : Map.Map Opt.GlobalComparable Opt.Node -> TList Opt.GlobalComparable -> Set.Set Opt.GlobalComparable -> Set.Set Opt.GlobalComparable
reachable nodes todo seen =
  case todo of
    [] ->
      seen

    global :: rest ->
      if Set.member global seen then
        reachable nodes rest seen
      else
        let
          deps =
            case Map.lookup global nodes of
              Nothing                             -> []
              Just (Opt.Define _ ds)              -> Set.toList ds
              Just (Opt.DefineTailFunc _ _ ds)    -> Set.toList ds
              Just (Opt.Ctor _ _)                 -> []
              Just (Opt.Enum _)                   -> []
              Just Opt.Box                        -> []
              Just (Opt.Link linked)              -> [ Opt.toGlobalComparable linked ]
              Just (Opt.Cycle _ _ _ ds)           -> Set.toList ds
              Just (Opt.Manager _)                -> []
              Just (Opt.Kernel _ ds)              -> Set.toList ds
              Just (Opt.PortIncoming _ ds)        -> Set.toList ds
              Just (Opt.PortOutgoing _ ds)        -> Set.toList ds
        in
        reachable nodes (deps ++ rest) (Set.insert global seen)


bCompilerLocalGraph : B.Binary Opt.LocalGraph
bCompilerLocalGraph =
  { put = \_ -> BP.mempty -- never written
  , get = CompilerArtifacts.getLocalGraph
  }



-- CHECK FOR DEBUG


checkForDebugUses : Objects -> Task z f g h ()
checkForDebugUses (Objects _ locals) =
  case Map.keys (Map.filter Nitpick.hasDebugUses locals) of
    []    -> Task.return ()
    m::ms -> Task.throw (Exit.GenerateCannotOptimizeDebugValues m ms)



-- GATHER MAINS


gatherMains : Pkg.Name -> Objects -> NE.TList Build.Root -> Map.Map ModuleName.Comparable Opt.Main
gatherMains pkg (Objects _ locals) roots =
  Map.fromList <| MMaybe.mapMaybe (lookupMain pkg locals) (NE.toList roots)


lookupMain : Pkg.Name -> Map.Map ModuleName.Raw Opt.LocalGraph -> Build.Root -> Maybe (ModuleName.Comparable, Opt.Main)
lookupMain pkg locals root =
  let
    toPair name (Opt.LocalGraph maybeMain _ _) =
      Maybe.map (Tuple.pair (ModuleName.toComparable <| ModuleName.Canonical pkg name)) <| maybeMain
  in
  case root of
    Build.Inside  name   -> Maybe.andThen (toPair name) <| Map.lookup name locals
    Build.Outside name g -> toPair name g



-- LOADING OBJECTS


type LoadingObjects =
  LoadingObjects
    {- foreign_mvar -} (MVar (Maybe Opt.GlobalGraph))
    {- local_mvars -} (Map.Map ModuleName.Raw (MVar (Maybe Opt.LocalGraph)))


loadObjects : FilePath -> Details.Details -> TList Build.Module -> Task z f g h LoadingObjects
loadObjects root details modules =
  Task.io <|
    IO.bind (Details.loadObjects root details) <| \mvar ->
    IO.bind (MList.traverse IO.pure IO.liftA2 (loadObject root) modules) <| \mvars ->
    IO.return <| LoadingObjects mvar (Map.fromList mvars)


loadObject : FilePath -> Build.Module -> IO f g h (ModuleName.Raw, MVar (Maybe Opt.LocalGraph))
loadObject root modul =
  case modul of
    Build.Fresh name _ graph ->
      IO.bind (MVar.new lensMVLocalGraph (Just graph)) <| \mvar ->
      IO.return (name, mvar)

    Build.Cached name _ _ ->
      IO.bind (MVar.newEmpty lensMVLocalGraph) <| \mvar ->
      IO.bind (MVar.wait lensMVLocalGraph mvar <| \() -> File.readBinaryCache lensLocalGraphCache Opt.bLocalGraph (Stuff.elmo root name)) <| \_ ->
      IO.return (name, mvar)



-- FINALIZE OBJECTS


type Objects =
  Objects
    {- foreign -} Opt.GlobalGraph
    {- locals -} (Map.Map ModuleName.Raw Opt.LocalGraph)


finalizeObjects : LoadingObjects -> Task z f g h Objects
finalizeObjects (LoadingObjects mvar mvars) =
  Task.eio identity <|
    IO.bind (MVar.read Details.lensMVGlobalGraph mvar) <| \result ->
    IO.bind (Map.traverse IO.pure IO.liftA2 (MVar.read lensMVLocalGraph) mvars) <| \results ->
    case Maybe.map2 Objects result (Map.sequenceA Just Maybe.map2 results) of
      Just loaded -> IO.return (Right loaded)
      Nothing     -> IO.return (Left Exit.GenerateCannotLoadArtifacts)


objectsToGlobalGraph : Objects -> Opt.GlobalGraph
objectsToGlobalGraph (Objects globals locals) =
  Map.foldr Opt.addLocalGraph globals locals



-- LOAD TYPES


loadTypes : FilePath -> Map.Map ModuleName.Comparable I.DependencyInterface -> TList Build.Module -> Task z f g h Extract.Types
loadTypes root ifaces modules =
  Task.eio identity <|
    IO.bind (MList.traverse IO.pure IO.liftA2 (loadTypesHelp root) modules) <| \mvars ->
    let foreigns = Extract.mergeMany (Map.elems (Map.mapWithKey Extract.fromDependencyInterface ifaces)) in
    IO.bind (MList.traverse IO.pure IO.liftA2 (MVar.read lensMVTypes) mvars) <| \results ->
    case MList.sequenceA Just Maybe.map2 results of
      Just ts -> IO.return (Right (Extract.merge foreigns (Extract.mergeMany ts)))
      Nothing -> IO.return (Left Exit.GenerateCannotLoadArtifacts)


loadTypesHelp : FilePath -> Build.Module -> IO f g h (MVar (Maybe Extract.Types))
loadTypesHelp root modul =
  case modul of
    Build.Fresh name iface _ ->
      MVar.new lensMVTypes (Just (Extract.fromInterface name iface))

    Build.Cached name _ ciMVar ->
      IO.bind (MVar.read Build.lensMVCachedInterface ciMVar) <| \cachedInterface ->
      case cachedInterface of
      Build.Unneeded ->
        IO.bind (MVar.newEmpty lensMVTypes) <| \mvar ->
        IO.bind (MVar.wait lensMVTypes mvar <| \() ->
          IO.rmap
            (File.readBinary I.bInterface (Stuff.elmi root name))
            (Maybe.map (Extract.fromInterface name))) <| \_ ->
        IO.return mvar

      Build.Loaded iface ->
        MVar.new lensMVTypes (Just (Extract.fromInterface name iface))

      Build.Corrupted ->
        MVar.new lensMVTypes Nothing

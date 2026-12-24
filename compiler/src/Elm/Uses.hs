{-# LANGUAGE BangPatterns #-}
module Elm.Uses
  ( Uses
  , modules
  --
  , Watch
  , unwatched
  , watch
  , finish
  --
  , names
  , value
  , typeHead
  , typeDecl
  , annotation
  , tipe
  , aliased
  , interface
  --
  , Prints
  , prints
  , stillCurrent
  --
  , eUses, dUses
  )
  where


import qualified Data.Bits as Bits
import qualified Data.ByteString as B
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BSL
import qualified Data.List as List
import qualified Data.Map as Map
import qualified Data.NonEmptyMap as NEM
import qualified Data.Set as Set
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.Word (Word64)
import System.IO.Unsafe (unsafePerformIO)

import qualified Array as A
import qualified Bytes.Decode as D
import qualified Bytes.Encode as E

import qualified AST.Prim.Fields as F
import qualified AST.Prim.Module as Module
import qualified AST.Prim.Name as N
import qualified AST.Prim.Tag as Tag
import qualified AST.Prim.TypeIndex as T
import qualified AST.Prim.TypeMask as M
import qualified AST.Prim.TypeName as T
import qualified AST.Prim.TypeVar as T
import qualified Elm.Interface as I
import qualified Elm.ModuleName as ModuleName


{-| @LAMDERA What a module uses of the other modules of its project.

A module used to compile again whenever the interface of something it imports had
changed at all. So a new constant in a module everything imports, or a new field in a
record passed around everywhere, compiled most of an app again to reach the same
result: in one app of 2,578 modules, adding one text to the user interface compiled 1,427
of them.

Now each module remembers what it looked at in other modules while it compiled, with a
fingerprint of each thing. When the interface of an import changes, the module compiles
again only if one of those fingerprints did.

The list is not worked out from the source by rules that would have to follow the
language. The compiler sees the interfaces of other modules through a Watch, which hands
out the same values wrapped so that evaluating one writes down that it was looked at.
What was never evaluated cannot have had any effect on the result.

What can be looked at without a trace is the shape of things: which names there are, what
kind of declaration each is, and the names of a record's fields. The comments at Use say
why each of those is covered.
-}
newtype Uses =
  Uses (Map.Map Module.Name Used)


data Used =
  Used
    { _names  :: !(Maybe Print)
    , _values :: !(Map.Map N.Name Print)
    , _heads  :: !(Map.Map T.Name Print)
    , _decls  :: !(Map.Map T.Name Print)
    , _bodies :: !(Map.Map T.Name Body)
    }


data Body
  = Whole !Print
  | Fields !(Map.Map N.Name Print)


{-| The modules something was used from. -}
modules :: Uses -> [Module.Name]
modules (Uses dict) =
  Map.keys dict



-- USE


data Use

  -- Every name the module exposes. For `import M exposing (..)`, and when two imports
  -- share a prefix (`import M as X`, `import N as X`): there a new name in M can shadow
  -- or clash with another one. With any other import, a module only depends on the names
  -- it says, and each of those is one of the uses below.
  = Names

  -- A value, or a name in `exposing (value)`.
  | Value N.Name

  -- That a type is there, whether it is an alias, how many arguments it takes, and if it
  -- can be compared. What a type annotation naming it depends on.
  | Head T.Name

  -- The whole declaration of a custom type. For any use of a constructor, also when it is
  -- only one of them: patterns are checked for missing cases against all of them.
  | Decl T.Name

  -- The body of an alias, for one that is not a record.
  | Body T.Name

  -- One field of a record alias.
  --
  -- The names of the other fields can be seen without a trace, but they only make a
  -- difference when the record is compared, or written out, as a whole. That looks at
  -- every field, and a record with every field in use is taken as a whole (see toBody), so
  -- then a new field is a change too. (When fields nobody uses are removed until only the
  -- ones in use are left, it stays a list of fields: it compiled when there were others, so
  -- it does not need the whole.)
  --
  -- In a record of an alias with type variables, fields the module does not read can be here
  -- too: Type.Closed.onlyUsed goes through them until it finds one that mentions the variable.
  -- If there is one, it is noted, and the answer is the same for as long as that field is. If
  -- there is none, every field was looked at. The ones it passes on the way depend on how the
  -- Map is balanced, so they can be others than in a build from scratch.
  | Field T.Name N.Name

  deriving (Eq, Ord)



-- WATCH


data Watch
  = Unwatched
  | Watch !ModuleName.Canonical !(IORef Seen) !(IORef Bodies)


type Seen =
  Map.Map Module.Name (Set.Set Use)


-- The body of each alias as this module sees it, so it is wrapped once.
type Bodies =
  Map.Map (Module.Name, T.Name) I.Aliased


{-| For what is compiled once, like the modules of packages. -}
unwatched :: Watch
unwatched =
  Unwatched


{-| For compiling the given module. It only watches modules of the same project: the
others cannot change without everything compiling again.
-}
watch :: ModuleName.Canonical -> IO Watch
watch home =
  Watch home <$> newIORef Map.empty <*> newIORef Map.empty


isWatched :: Watch -> ModuleName.Canonical -> Bool
isWatched w (ModuleName.Canonical pkg name) =
  case w of
    Unwatched -> False
    Watch (ModuleName.Canonical ownPkg ownName) _ _ -> pkg == ownPkg && name /= ownName


-- The value, wrapped so that evaluating it writes down the use.
{-# NOINLINE note #-}
note :: Watch -> ModuleName.Canonical -> Use -> a -> a
note w home@(ModuleName.Canonical _ name) use a =
  case w of
    Watch _ seen _ | isWatched w home ->
      unsafePerformIO $
        do  atomicModifyIORef' seen $ \dict ->
              (Map.insertWith (\_ uses -> Set.insert use uses) name (Set.singleton use) dict, ())
            return a

    _ ->
      a


names :: Watch -> ModuleName.Canonical -> a -> a
names w home =
  note w home Names


value :: Watch -> ModuleName.Canonical -> N.Name -> a -> a
value w home name =
  note w home (Value name)


typeHead :: Watch -> ModuleName.Canonical -> T.Name -> a -> a
typeHead w home name =
  note w home (Head name)


{-| The whole declaration, of a custom type or an alias. -}
typeDecl :: Watch -> ModuleName.Canonical -> T.Name -> a -> a
typeDecl w home name a =
  note w home (Head name) (note w home (Decl name) a)


annotation :: Watch -> I.Annotation -> I.Annotation
annotation w anno@(I.Forall vars t) =
  case w of
    Unwatched   -> anno
    Watch _ _ _ -> I.Forall vars (tipe w t)


{-| The body of an alias, from where it is declared. -}
aliased :: Watch -> ModuleName.Canonical -> T.Name -> I.Aliased -> I.Aliased
aliased w home@(ModuleName.Canonical _ moduleName) name body =
  case w of
    Watch _ _ bodies | isWatched w home ->
      unsafePerformIO $ atomicModifyIORef' bodies $ \dict ->
        let key = (moduleName, name) in
        case Map.lookup key dict of
          Just view -> (dict, view)
          Nothing   -> let view = viewBody w home name body in (Map.insert key view dict, view)

    _ ->
      body


viewBody :: Watch -> ModuleName.Canonical -> T.Name -> I.Aliased -> I.Aliased
viewBody w home name (I.Aliased body) =
  I.Aliased $
    case body of
      I.TRecord (F.Fields order dict) ->
        I.TRecord (F.Fields order (NEM.mapWithKey (\field t -> note w home (Field name field) (tipe w t)) dict))

      _ ->
        note w home (Body name) (tipe w body)


tipe :: Watch -> I.Type -> I.Type
tipe w t =
  case t of
    I.TLambda a b cs    -> I.TLambda (go a) (go b) (map go cs)
    I.TVar _            -> t
    I.TType  h n m xs   -> I.TType  h n m (A.map go xs)
    I.TAlias h n m xs a -> I.TAlias h n m (A.map go xs) (aliased w h n a)
    I.TUnit             -> t
    I.TPair   a b       -> I.TPair   (go a) (go b)
    I.TTriple a b c     -> I.TTriple (go a) (go b) (go c)
    I.TEmpty            -> t
    I.TRecord fs        -> I.TRecord (F.map go fs)
    I.TExtRec fs i      -> I.TExtRec (F.map go fs) i
  where
    go = tipe w


{-| A whole interface, for code that looks things up in it (Wire3). -}
interface :: Watch -> Module.Name -> I.Interface -> I.Interface
interface w name iface@(I.Interface pkg values types binops) =
  let
    home = ModuleName.Canonical pkg name

    viewDecl n decl =
      case decl of
        I.UnionOpen    u -> I.UnionOpen    (viewUnion n u)
        I.UnionClosed  u -> I.UnionClosed  (viewUnion n u)
        I.UnionPrivate u -> I.UnionPrivate (viewUnion n u)
        I.AliasPublic  a -> I.AliasPublic  (viewAlias n a)
        I.AliasPrivate a -> I.AliasPrivate (viewAlias n a)

    viewUnion n (I.Union mask vars variants) =
      note w home (Decl n) $ I.Union mask vars (viewVariants variants)

    viewAlias n (I.Alias mask vars body) =
      note w home (Head n) $ I.Alias mask vars (aliased w home n body)

    viewVariants variants =
      case variants of
        I.Variants table -> I.Variants (Tag.map (\(I.Variant n ts) -> I.Variant n (map (tipe w) ts)) table)
        I.Enum _         -> variants
        I.Vector n a b c -> I.Vector n (tipe w a) (tipe w b) (map (tipe w) c)
        I.Box n a        -> I.Box n (tipe w a)
        I.Void _         -> variants
  in
  if isWatched w home
    then
      I.Interface pkg
        (Map.mapWithKey (\n anno -> value w home n (annotation w anno)) values)
        (Map.mapWithKey viewDecl types)
        binops
    else
      iface



-- FINISH


{-| What was used, with a fingerprint of each thing. Only once the interface and the
objects of the module are written: until then, not everything that will be looked at has
been.
-}
finish :: Watch -> (Module.Name -> IO (Maybe Prints)) -> IO Uses
finish w getPrints =
  case w of
    Unwatched ->
      return (Uses Map.empty)

    Watch _ seen _ ->
      do  dict <- readIORef seen
          Uses <$> Map.traverseWithKey toUsed dict
  where
    toUsed name uses =
      do  maybePrints <- getPrints name
          return $
            case maybePrints of
              Just ps -> Set.foldl' (add ps) (Used Nothing Map.empty Map.empty Map.empty (toBodies ps uses)) uses
              Nothing -> Used (Just missing) Map.empty Map.empty Map.empty Map.empty

    add ps used use =
      case use of
        Names     -> used { _names  = Just (_p_names ps) }
        Value n   -> used { _values = Map.insert n (lookupPrint n (_p_values ps)) (_values used) }
        Head n    -> used { _heads  = Map.insert n (lookupPrint n (_p_heads  ps)) (_heads  used) }
        Decl n    -> used { _decls  = Map.insert n (lookupPrint n (_p_decls  ps)) (_decls  used) }
        Body _    -> used -- see toBodies
        Field _ _ -> used -- see toBodies


toBodies :: Prints -> Set.Set Use -> Map.Map T.Name Body
toBodies ps uses =
    Map.mapWithKey toBody (Set.foldl' gather Map.empty uses)
  where
    gather dict use =
      case use of
        Body  n   -> Map.insertWith (\_ _ -> Nothing) n Nothing dict
        Field n f -> Map.insertWith (\_ old -> fmap (f:) old) n (Just [f]) dict
        Names     -> dict
        Value _   -> dict
        Head _    -> dict
        Decl _    -> dict

    toBody name maybeFields =
      case (maybeFields, Map.lookup name (_p_fields ps)) of
        (Just used, Just fields) | List.length used < Map.size fields ->
          Fields (Map.fromList (map (\f -> (f, lookupPrint f fields)) used))

        _ ->
          Whole (lookupPrint name (_p_bodies ps))


lookupPrint :: (Ord k) => k -> Map.Map k Print -> Print
lookupPrint =
  Map.findWithDefault missing



-- PRINTS


{-| The fingerprint of everything in an interface, each worked out when it is asked for. -}
data Prints =
  Prints
    { _p_names  :: Print
    , _p_values :: Map.Map N.Name Print
    , _p_heads  :: Map.Map T.Name Print
    , _p_decls  :: Map.Map T.Name Print
    , _p_bodies :: Map.Map T.Name Print
    , _p_fields :: Map.Map T.Name (Map.Map N.Name Print) -- of the record aliases
    }


prints :: I.Interface -> Prints
prints (I.Interface _ values types _) =
  Prints
    { _p_names  = toPrint (eNames values types)
    , _p_values = Map.map (toPrint . eAnnotation) values
    , _p_heads  = Map.map (toPrint . eHead) types
    , _p_decls  = Map.map (toPrint . eDecl) types
    , _p_bodies = Map.map toPrint (Map.mapMaybe (I.extract (const Nothing) (\(I.Alias _ _ (I.Aliased t)) -> Just (eType t))) types)
    , _p_fields = Map.mapMaybe (I.extract (const Nothing) toFields) types
    }
  where
    toFields (I.Alias _ _ (I.Aliased body)) =
      case body of
        I.TRecord fs -> Just (Map.map (toPrint . eType) (NEM.toDict (F.toNEM fs)))
        _            -> Nothing


{-| Whether everything that was used of a module is the same in its interface now. -}
stillCurrent :: Uses -> Module.Name -> Prints -> Bool
stillCurrent (Uses dict) name ps =
  case Map.lookup name dict of
    Nothing ->
      True

    Just (Used maybeNames values heads decls bodies) ->
      maybe True (isSame (Just (_p_names ps))) maybeNames
      && allSame values (_p_values ps)
      && allSame heads  (_p_heads  ps)
      && allSame decls  (_p_decls  ps)
      && and (Map.mapWithKey sameBody bodies)
  where
    sameBody n body =
      case body of
        Whole p   -> isSame (Map.lookup n (_p_bodies ps)) p
        Fields fs -> maybe False (allSame fs) (Map.lookup n (_p_fields ps))


allSame :: (Ord k) => Map.Map k Print -> Map.Map k Print -> Bool
allSame old new =
  and (Map.mapWithKey (\k p -> isSame (Map.lookup k new) p) old)


isSame :: Maybe Print -> Print -> Bool
isSame new old =
  old /= missing && new == Just old



-- PRINT


data Print =
  Print !Word64 !Word64
  deriving (Eq)


-- Of something that is not there. It is the same as nothing, so what used it compiles
-- again the next time a module it imports changes.
missing :: Print
missing =
  Print 0 0


-- FNV-1a, twice with different primes and offsets.
toPrint :: E.Builder -> Print
toPrint builder =
  BSL.foldlChunks (B.foldl' step) (Print 0xcbf29ce484222325 0x9ae16a3b2f90404f) (BB.toLazyByteString builder)
  where
    step (Print a b) byte =
      let
        w = fromIntegral byte
      in
      Print
        ((a `Bits.xor` w) * 0x100000001b3)
        (Bits.rotateL ((b `Bits.xor` w) * 0x9e3779b97f4a7c15) 29)



-- ENCODE WHAT IS PRINTED
--
-- Like the encoders in Elm.Interface, but every alias goes by name: its body is a use of
-- its own.


eNames :: Map.Map N.Name I.Annotation -> Map.Map T.Name I.TypeDecl -> E.Builder
eNames values types =
  E.list32 N.encode (Map.keys values)
  <> E.dict32 T.encode eShape types
  where
    eShape decl =
      case decl of
        I.UnionOpen (I.Union _ _ vs)             -> E.u8 0 <> E.list32 N.encode (variantNames vs)
        I.UnionClosed _                          -> E.u8 1
        I.UnionPrivate _                         -> E.u8 2
        I.AliasPublic (I.Alias _ _ (I.Aliased t)) -> E.u8 3 <> E.bool (isRecord t)
        I.AliasPrivate _                         -> E.u8 4

    isRecord body =
      case body of
        I.TRecord _ -> True
        I.TEmpty    -> True
        _           -> False


variantNames :: I.Variants -> [N.Name]
variantNames variants =
  case variants of
    I.Variants table -> Tag.unpack table (\_ ns -> ns) (\_ (I.Variant n _) -> n)
    I.Enum table     -> Tag.unpack table (\_ ns -> ns) (\_ n -> n)
    I.Vector n _ _ _ -> [n]
    I.Box n _        -> [n]
    I.Void n         -> [n]


eHead :: I.TypeDecl -> E.Builder
eHead decl =
  case decl of
    I.UnionOpen    (I.Union m vs _) -> E.u8 0 <> M.eMask m <> E.array8 T.eVar vs
    I.UnionClosed  (I.Union m vs _) -> E.u8 1 <> M.eMask m <> E.array8 T.eVar vs
    I.UnionPrivate (I.Union m vs _) -> E.u8 2 <> M.eMask m <> E.array8 T.eVar vs
    I.AliasPublic  (I.Alias m vs _) -> E.u8 3 <> M.eMask m <> E.array8 T.eVar vs
    I.AliasPrivate (I.Alias m vs _) -> E.u8 4 <> M.eMask m <> E.array8 T.eVar vs


eDecl :: I.TypeDecl -> E.Builder
eDecl decl =
  eHead decl <> I.extract eUnion eAlias decl
  where
    eAlias (I.Alias _ _ (I.Aliased t)) = eType t
    eUnion (I.Union _ _ vs) =
      case vs of
        I.Variants table -> E.u8 0 <> Tag.eTable (\(I.Variant n ts) -> N.encode n <> E.list8 eType ts) table
        I.Enum table     -> E.u8 1 <> Tag.eTable N.encode table
        I.Vector n a b c -> E.u8 2 <> N.encode n <> eType a <> eType b <> E.list8 eType c
        I.Box n a        -> E.u8 3 <> N.encode n <> eType a
        I.Void n         -> E.u8 4 <> N.encode n


eAnnotation :: I.Annotation -> E.Builder
eAnnotation (I.Forall vars t) =
  E.array8 T.eVar vars <> eType t


eType :: I.Type -> E.Builder
eType t =
  case t of
    I.TLambda a b cs    -> E.u8 0 <> eType a <> eType b <> E.list8 eType cs
    I.TVar i            -> E.u8 1 <> T.eIndex i
    I.TType  h n m xs   -> E.u8 2 <> ModuleName.eCanonical h <> T.encode n <> M.eMask m <> E.array8 eType xs
    I.TAlias h n m xs _ -> E.u8 3 <> ModuleName.eCanonical h <> T.encode n <> M.eMask m <> E.array8 eType xs
    I.TUnit             -> E.u8 4
    I.TPair   a b       -> E.u8 5 <> eType a <> eType b
    I.TTriple a b c     -> E.u8 6 <> eType a <> eType b <> eType c
    I.TEmpty            -> E.u8 7
    I.TRecord fs        -> E.u8 8 <> F.encode eType fs
    I.TExtRec fs i      -> E.u8 9 <> F.encode eType fs <> T.eIndex i



-- BINARY


eUses :: Uses -> E.Builder
eUses (Uses dict) =
  E.dict32 Module.eName eUsed dict


dUses :: D.Decoder Uses
dUses =
  Uses <$> D.dict32 Module.dName dUsed


eUsed :: Used -> E.Builder
eUsed (Used ns vs hs ds bs) =
  E.maybe ePrint ns
  <> E.dict32 N.encode ePrint vs
  <> E.dict32 T.encode ePrint hs
  <> E.dict32 T.encode ePrint ds
  <> E.dict32 T.encode eBody bs


dUsed :: D.Decoder Used
dUsed =
  D.map5 Used
    (D.maybe dPrint)
    (D.dict32 N.decode dPrint)
    (D.dict32 T.decode dPrint)
    (D.dict32 T.decode dPrint)
    (D.dict32 T.decode dBody)


eBody :: Body -> E.Builder
eBody body =
  case body of
    Whole p   -> E.u8 0 <> ePrint p
    Fields fs -> E.u8 1 <> E.dict32 N.encode ePrint fs


dBody :: D.Decoder Body
dBody =
  do  tag <- D.u8
      case tag of
        0 -> D.map1 Whole dPrint
        1 -> D.map1 Fields (D.dict32 N.decode dPrint)
        _ -> D.expecting "Body"


ePrint :: Print -> E.Builder
ePrint (Print a b) =
  E.u64 a <> E.u64 b


dPrint :: D.Decoder Print
dPrint =
  D.map2 Print D.u64 D.u64

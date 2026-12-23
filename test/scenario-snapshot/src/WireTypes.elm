module WireTypes exposing (..)

{-| Every kind of type a snapshot has to write out. -}

import Array
import Dict
import Subdir.Subsubdir.SubsubdirType
import Set
import Time


type alias AliasInt =
    Int


type ExternalCustom threadedTvar
    = AlphabeticallyLast
    | AlphabeticallyFirst
    | AlphabeticallyKMiddleThreaded threadedTvar


type alias Emoji =
    { available : OptionalData Bool
    }


type OptionalData a
    = Included a


type alias AllTypes =
    { int : Int
    , float : Float
    , bool : Bool
    , char : Char
    , string : String
    , listInt : List Int
    , setFloat : Set.Set Float
    , arrayString : Array.Array String
    , dict : Dict.Dict String (List Int)
    , time : Time.Posix
    , order : Order
    , union : AllUnion
    , unit : ()
    , externalCustom : ExternalCustom Int
    , reactions : OptionalData (List Emoji)
    }


type alias SubRecursiveRecord =
    { recurse : AllTypes
    }


type ExternalCustomBasic
    = Custom1
    | Custom2


type OnlyUsedInPhantom
    = OnlyUsedInPhantom


type Phantom a
    = Phantom String


type alias ExternalAliasTuple =
    ( Float, Bool )


type AllUnion
    = ValueStandalone
    | ValueInt Int
    | ValueFloat Float
    | ValueBool Bool
    | ValueChar Char
    | ValueString String
    | ValueListBool (List Bool)
    | ValueSetFloat (Set.Set Float)
    | ValueArrayString (Array.Array String)
    | ValueDict (Dict.Dict String (List Int))
    | ValueTime Time.Posix
    | ValueOrder Order
    | ValueUnit ()
    | ValueAliased AliasInt
    | ValueRecursive AllUnion
    | ValueSubRecursive SubRecursiveRecord
    | ValueDeep Subdir.Subsubdir.SubsubdirType.DeepRec
    | ValueTwoParams Bool Char
    | ValueTuple ( Int, String )
    | ValueTriple ( Int, String, Bool )
    | ValueResult (Result String Int)
    | ValueCustom (ExternalCustom Int)
    | ValueCustomDeep Subdir.Subsubdir.SubsubdirType.DeepCustom
    | ValueCustomBasic ExternalCustomBasic
    | ValuePhantom (Phantom OnlyUsedInPhantom)
    | ValueAliasTuple ExternalAliasTuple
    | ValueAll AllTypes


type alias AnotherParamRecord threadedTvar =
    { threaded2 : threadedTvar
    }


type alias SubRecord threadedTvar =
    { subtype : Int
    , threaded : threadedTvar
    }


type alias SubSubRecordAlias threadedTvar =
    SubRecord threadedTvar


type alias SubRecordAlias threadedTvar =
    SubSubRecordAlias threadedTvar


type alias ExternalRecord threadedTvar =
    { ext : ExternalCustom threadedTvar
    , sub : SubRecordAlias threadedTvar
    , alphaFirst : Int
    , allUnion : AllUnion
    }

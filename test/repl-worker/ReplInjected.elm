module ReplInjected exposing (Id(..), Tree(..), User, decodeTree, encodeId, encodeTree, isDevelopment, roundTrip)

-- For test/repl-worker: names only the Lamdera compiler defines. Types.elm imports
-- this module, so if the REPL can't compile it, fem, bem, ... are not in scope.

import Env
import Lamdera.Wire3
import ReplHelpers
import ReplPorts


type Id
    = Id Int


type alias User =
    { id : Id, name : String, shape : ReplHelpers.Shape }


type Tree a
    = Leaf
    | Node (Tree a) a (Tree a)


isDevelopment : Bool
isDevelopment =
    case Env.mode of
        Env.Development ->
            True

        Env.Production ->
            False


encodeId : Id -> Lamdera.Wire3.Encoder
encodeId =
    w3_encode_Id


encodeTree : (a -> Lamdera.Wire3.Encoder) -> Tree a -> Lamdera.Wire3.Encoder
encodeTree =
    w3_encode_Tree


decodeTree : Lamdera.Wire3.Decoder a -> Lamdera.Wire3.Decoder (Tree a)
decodeTree =
    w3_decode_Tree


roundTrip : User -> Maybe User
roundTrip user =
    Lamdera.Wire3.bytesDecode w3_decode_User (Lamdera.Wire3.bytesEncode (w3_encode_User user))

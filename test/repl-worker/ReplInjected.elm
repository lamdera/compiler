module ReplInjected exposing (Id(..), encodeId, isDevelopment)

-- For test/repl-worker: names only the Lamdera compiler defines. Types.elm imports
-- this module, so if the REPL can't compile it, fem, bem, ... are not in scope.

import Env
import Lamdera.Wire3


type Id
    = Id Int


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

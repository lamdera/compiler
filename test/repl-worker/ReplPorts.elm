port module ReplPorts exposing (receiveBytes, sendBytes)

-- For test/repl-worker, see ReplInjected: Bytes in ports, which only the Lamdera
-- compiler accepts.

import Bytes exposing (Bytes)


port sendBytes : { bytes : Bytes, others : List (Maybe Bytes) } -> Cmd msg


port receiveBytes : (Bytes -> msg) -> Sub msg

module LamderaGenerated exposing (currentVersion)

{-| Stand-in for the LamderaGenerated module the compiler generates for every Lamdera
backend. The backend injection (extra/Lamdera/Injection.hs) logs every msg under
currentVersion, the version the backend was built as. It differs from the harness's
global.config.version on purpose, like a new app's during an Evergreen upgrade.
-}


currentVersion : Int
currentVersion =
    9
